package com.adrninistrator.jacg.compatibility;

import com.adrninistrator.jacg.dto.compatibility.FieldSignature;
import com.adrninistrator.jacg.dto.compatibility.MethodSignature;
import com.adrninistrator.javacg2.metadata.JavaCG2ClassMetadata;
import com.adrninistrator.javacg2.metadata.JavaCG2ClassMetadataScanner;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.File;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;

/**
 * 升级前全量包的类/方法/字段索引（2026-11-14）
 * <p>
 * 用于给当前检查结果附加：
 * - 旧包有、新包无 → 升级删除（removedInUpgrade）
 * - 旧包也没有 → 历史遗留（preExistingMissing）
 * - 类存在但方法/字段不存在或签名变化 → 升级变更
 * <p>
 * 数据来源严格限定为升级前全量发布包内的 jar；不依赖任何外部依赖声明文件。
 * 字节码解析统一使用 javacg2 的 {@link JavaCG2ClassMetadataScanner}（流式逐类回调），本类不直接依赖 BCEL。
 *
 * @author adrninistrator
 * @since 4.1.2.4
 */
public final class CompatibilityBaselineIndex {

    private static final Logger logger = LoggerFactory.getLogger(CompatibilityBaselineIndex.class);

    private static final String MERGED_JAR_FLAG = "javacg2_merged";

    // 基线包索引缓存：同一路径/jar 指纹复用，避免类级 triage 与方法级结果增强重复扫描
    // 有界 LRU（容量 2）：单个索引约 250–350MB，旧包解压目录每次升级都会新增，避免长跑服务中堆积历史索引
    private static final int MAX_CACHE_SIZE = 2;
    private static final Map<String, CachedIndex> INDEX_CACHE = Collections.synchronizedMap(
            new LinkedHashMap<String, CachedIndex>(8, 0.75f, true) {
                @Override
                protected boolean removeEldestEntry(Map.Entry<String, CachedIndex> eldest) {
                    return size() > MAX_CACHE_SIZE;
                }
            });
    // 正在预加载的索引：旧包准备阶段异步预加载，与新包解析并行，triage 时直接命中
    private static final Map<String, CompletableFuture<CompatibilityBaselineIndex>> LOADING_FUTURE_MAP = new ConcurrentHashMap<>();
    private static final ExecutorService PRELOAD_EXECUTOR = Executors.newSingleThreadExecutor(r -> {
        Thread thread = new Thread(r, "jacg-baseline-index-preload");
        thread.setDaemon(true);
        return thread;
    });

    private final Set<String> classNames = new HashSet<>();
    // 类名 -> 提供该类的旧包 jar（同名类可能来自多个 jar）
    private final Map<String, Set<String>> classJarMap = new HashMap<>();
    // 类名 -> 方法键（methodName(args)|returnType）
    private final Map<String, Set<String>> methodMap = new HashMap<>();
    // 类名 -> 字段键（fieldName:fieldType）
    private final Map<String, Set<String>> fieldMap = new HashMap<>();
    // 类名 -> 直接父类（旧包的继承信息，等价于 extends_impl；用于识别父类/接口提供的方法）
    private final Map<String, String> superClassMap = new HashMap<>();
    // 类名 -> 直接接口（同上）
    private final Map<String, Set<String>> interfaceMap = new HashMap<>();

    private CompatibilityBaselineIndex() {
    }

    /**
     * 扫描升级前全量包根目录（递归包含 jar；同时支持单个 jar）
     *
     * @param root 旧包根目录/文件
     * @return 索引；root 无效或未扫描到有效内容时返回 null
     */
    public static CompatibilityBaselineIndex load(File root) {
        if (root == null || !root.exists()) {
            logger.warn("基线包目录不存在，跳过基线比对: {}", root);
            return null;
        }
        String cacheKey = genCacheKey(root);
        long lastModified = root.lastModified();
        CachedIndex cached = INDEX_CACHE.get(cacheKey);
        if (cached != null && cached.lastModified == lastModified) {
            logger.info("升级前基线包索引命中缓存: {}", cacheKey);
            return cached.index;
        }
        CompletableFuture<CompatibilityBaselineIndex> loading = LOADING_FUTURE_MAP.get(cacheKey);
        if (loading != null) {
            logger.info("等待旧包基线索引预加载完成: {}", cacheKey);
            return loading.join();
        }
        return loadInternal(root, cacheKey, lastModified);
    }

    /**
     * 异步预加载基线索引（旧包准备阶段调用，与新包解析并行）
     */
    public static void preload(File root) {
        if (root == null || !root.exists()) {
            return;
        }
        String cacheKey = genCacheKey(root);
        long lastModified = root.lastModified();
        CachedIndex cached = INDEX_CACHE.get(cacheKey);
        if (cached != null && cached.lastModified == lastModified) {
            return;
        }
        LOADING_FUTURE_MAP.computeIfAbsent(cacheKey, key -> CompletableFuture
                .supplyAsync(() -> loadInternal(root, key, lastModified), PRELOAD_EXECUTOR)
                .whenComplete((index, throwable) -> LOADING_FUTURE_MAP.remove(key)));
        logger.info("旧包基线索引开始异步预加载: {}", cacheKey);
    }

    private static String genRootPath(File root) {
        try {
            return root.getCanonicalPath();
        } catch (Exception e) {
            return root.getAbsolutePath();
        }
    }

    private static String genCacheKey(File root) {
        // 加入 jar 文件指纹，避免 jar 原地替换（目录 mtime 不变）时命中旧索引
        return genRootPath(root) + "#" + calcJarFingerprint(root);
    }

    /**
     * 目录被清理/替换后主动失效对应缓存，避免长跑服务保留已删除旧包的索引
     */
    public static void evict(File root) {
        if (root == null) {
            return;
        }
        String prefix = genRootPath(root) + "#";
        synchronized (INDEX_CACHE) {
            INDEX_CACHE.keySet().removeIf(key -> key.startsWith(prefix));
        }
    }

    /**
     * 计算 jar 文件指纹：jar 数 + 总大小 + 最大修改时间
     */
    private static String calcJarFingerprint(File file) {
        long[] fingerprint = new long[3];
        collectJarFingerprint(file, fingerprint);
        return fingerprint[0] + ":" + fingerprint[1] + ":" + fingerprint[2];
    }

    private static void collectJarFingerprint(File file, long[] fingerprint) {
        if (file == null || !file.exists()) {
            return;
        }
        if (file.isFile()) {
            if (file.getName().endsWith(".jar") && !file.getName().contains(MERGED_JAR_FLAG)) {
                fingerprint[0]++;
                fingerprint[1] += file.length();
                fingerprint[2] = Math.max(fingerprint[2], file.lastModified());
            }
            return;
        }
        File[] children = file.listFiles();
        if (children == null) {
            return;
        }
        for (File child : children) {
            collectJarFingerprint(child, fingerprint);
        }
    }

    private static CompatibilityBaselineIndex loadInternal(File root, String cacheKey, long lastModified) {
        long start = System.currentTimeMillis();
        CompatibilityBaselineIndex index = new CompatibilityBaselineIndex();
        int jarNum = index.scanDir(root);
        Runtime runtime = Runtime.getRuntime();
        long usedHeapMb = (runtime.totalMemory() - runtime.freeMemory()) >> 20;
        logger.info("升级前基线包扫描完成: jar数={}, 类数={}, 方法键数={}, 字段键数={}, 耗时={}ms, 当前堆已用={}MB",
                jarNum, index.classNames.size(), index.countMapValues(index.methodMap),
                index.countMapValues(index.fieldMap), System.currentTimeMillis() - start, usedHeapMb);
        if (jarNum == 0 || index.classNames.isEmpty()) {
            // 配置错误/空目录时不能当作“旧包也没有”，否则会把全部缺失类误判为历史遗留
            logger.warn("升级前基线包未扫描到有效 jar/类，跳过基线比对: {}", root.getAbsolutePath());
            return null;
        }
        INDEX_CACHE.put(cacheKey, new CachedIndex(lastModified, index));
        return index;
    }

    public boolean containsClass(String className) {
        return className != null && classNames.contains(className);
    }

    /**
     * 获取旧包中提供指定类的 jar 路径（同名类可能来自多个 jar）
     *
     * @param className 类名
     * @return jar 路径集合；不存在时返回空集合
     */
    public Set<String> getJarPaths(String className) {
        Set<String> jarPaths = classJarMap.get(className);
        return jarPaths == null ? Collections.emptySet() : jarPaths;
    }

    /**
     * 判断旧包中是否存在指定方法。
     *
     * @param className    类名
     * @param methodWithArgs 方法名(参数类型...)，不带类名，如 foo(java.lang.String)
     * @param returnType   返回类型；为空时不比较返回类型
     */
    public boolean containsMethod(String className, String methodWithArgs, String returnType) {
        Set<String> methodKeys = methodMap.get(className);
        if (methodKeys == null || methodWithArgs == null) {
            return false;
        }
        if (returnType == null || returnType.trim().isEmpty()) {
            String prefix = methodWithArgs + "|";
            for (String key : methodKeys) {
                if (key.startsWith(prefix)) {
                    return true;
                }
            }
            return false;
        }
        return methodKeys.contains(methodWithArgs + "|" + returnType);
    }

    public boolean containsMethodName(String className, String methodName) {
        Set<String> methodKeys = methodMap.get(className);
        if (methodKeys == null || methodName == null) {
            return false;
        }
        // 方法键格式：methodName(args)|returnType；仅用于少量复核记录，按前缀匹配即可
        String prefix = methodName + "(";
        for (String methodKey : methodKeys) {
            if (methodKey.startsWith(prefix)) {
                return true;
            }
        }
        return false;
    }

    public boolean containsField(String className, String fieldName, String fieldType) {
        Set<String> fieldKeys = fieldMap.get(className);
        if (fieldKeys == null || fieldName == null) {
            return false;
        }
        if (fieldType == null || fieldType.trim().isEmpty()) {
            for (String key : fieldKeys) {
                if (key.startsWith(fieldName + ":")) {
                    return true;
                }
            }
            return false;
        }
        return fieldKeys.contains(fieldName + ":" + fieldType);
    }

    public boolean containsFieldName(String className, String fieldName) {
        return containsField(className, fieldName, null);
    }

    /**
     * 判断旧包中是否存在指定方法（沿父类/接口查找）
     * <p>
     * 方法调用点记录的被调用类可能是子类（静态类型），方法实际声明在父类/接口时，
     * 仅查直接方法会误判为“旧包有该类但无此方法”。此方法用于修正升级删除归因。
     */
    public boolean containsMethodInHierarchy(MethodSignature signature) {
        return walkSuperTypes(signature.getClassName(), new HashSet<>(),
                className -> containsMethod(className, signature.getMethodWithArgs(), signature.getReturnType()));
    }

    /**
     * 查找旧包中声明指定方法的类（沿父类/接口查找）
     * <p>
     * 用于升级删除清单的 jar/artifact 归属：继承方法应归属声明它的父类/接口所在 jar，
     * 而不是调用点记录的子类 jar。
     *
     * @return 声明类名；不存在返回 null
     */
    public String findMethodDeclaringClass(MethodSignature signature) {
        String[] declaringClassHolder = new String[1];
        walkSuperTypes(signature.getClassName(), new HashSet<>(), className -> {
            if (containsMethod(className, signature.getMethodWithArgs(), signature.getReturnType())) {
                declaringClassHolder[0] = className;
                return true;
            }
            return false;
        });
        return declaringClassHolder[0];
    }

    /**
     * 获取旧包中声明指定方法的全部类所在 jar（继承方法可能由多个父类/接口声明）
     */
    public Set<String> getMethodJarPathsInHierarchy(MethodSignature signature) {
        Set<String> jarPathSet = new HashSet<>();
        walkSuperTypes(signature.getClassName(), new HashSet<>(), className -> {
            if (containsMethod(className, signature.getMethodWithArgs(), signature.getReturnType())) {
                jarPathSet.addAll(getJarPaths(className));
            }
            return false;
        });
        return jarPathSet;
    }

    /**
     * 判断旧包的类或其父类/接口中是否存在指定方法名（用于识别“同名方法但签名不同”）
     */
    public boolean containsMethodNameInHierarchy(String className, String methodName) {
        return walkSuperTypes(className, new HashSet<>(), currentClass -> containsMethodName(currentClass, methodName));
    }

    /**
     * 判断旧包中是否存在指定字段（沿父类/接口查找；字段也可能声明在父类）
     */
    public boolean containsFieldInHierarchy(FieldSignature signature) {
        return walkSuperTypes(signature.getClassName(), new HashSet<>(),
                className -> containsField(className, signature.getFieldName(), signature.getFieldType()));
    }

    /**
     * 查找旧包中声明指定字段的类（沿父类/接口查找）
     */
    public String findFieldDeclaringClass(FieldSignature signature) {
        String[] declaringClassHolder = new String[1];
        walkSuperTypes(signature.getClassName(), new HashSet<>(), className -> {
            if (containsField(className, signature.getFieldName(), signature.getFieldType())) {
                declaringClassHolder[0] = className;
                return true;
            }
            return false;
        });
        return declaringClassHolder[0];
    }

    /**
     * 获取旧包中声明指定字段的全部类所在 jar
     */
    public Set<String> getFieldJarPathsInHierarchy(FieldSignature signature) {
        Set<String> jarPathSet = new HashSet<>();
        walkSuperTypes(signature.getClassName(), new HashSet<>(), className -> {
            if (containsField(className, signature.getFieldName(), signature.getFieldType())) {
                jarPathSet.addAll(getJarPaths(className));
            }
            return false;
        });
        return jarPathSet;
    }

    /**
     * 判断旧包的类或其父类/接口中是否存在指定字段名（用于识别“同名字段但类型不同”）
     */
    public boolean containsFieldNameInHierarchy(String className, String fieldName) {
        return walkSuperTypes(className, new HashSet<>(), currentClass -> containsField(currentClass, fieldName, null));
    }

    /**
     * 沿旧包父类/接口遍历；visitor 返回 true 时停止遍历。
     */
    private boolean walkSuperTypes(String className, Set<String> visited, SuperTypeVisitor visitor) {
        if (className == null || !visited.add(className)) {
            return false;
        }
        if (visitor.visit(className)) {
            return true;
        }
        String superClassName = superClassMap.get(className);
        if (superClassName != null && walkSuperTypes(superClassName, visited, visitor)) {
            return true;
        }
        Set<String> interfaceNames = interfaceMap.get(className);
        if (interfaceNames != null) {
            for (String interfaceName : interfaceNames) {
                if (walkSuperTypes(interfaceName, visited, visitor)) {
                    return true;
                }
            }
        }
        return false;
    }

    private interface SuperTypeVisitor {
        boolean visit(String className);
    }

    public int size() {
        return classNames.size();
    }

    private int countMapValues(Map<String, Set<String>> map) {
        int count = 0;
        for (Set<String> set : map.values()) {
            count += set.size();
        }
        return count;
    }

    private int scanDir(File file) {
        try {
            // 字节码解析统一由 javacg2 提供（流式逐类回调，不累积全部类的元数据）
            return JavaCG2ClassMetadataScanner.scan(file,
                    jar -> !jar.getName().contains(MERGED_JAR_FLAG),
                    this::addClass);
        } catch (Exception e) {
            logger.warn("基线包扫描失败，跳过: {}", file.getAbsolutePath(), e);
            return 0;
        }
    }

    private void addClass(String jarPath, JavaCG2ClassMetadata classMetadata) {
        String className = classMetadata.getClassName();
        classNames.add(className);
        classJarMap.computeIfAbsent(className, k -> new HashSet<>()).add(jarPath);
        // 旧包继承信息（等价于 extends_impl），供继承方法/字段判定
        String superClassName = classMetadata.getSuperClassName();
        if (superClassName != null && !superClassName.isEmpty()) {
            superClassMap.put(className, superClassName);
        }
        List<String> interfaceNames = classMetadata.getInterfaceNames();
        if (interfaceNames != null && !interfaceNames.isEmpty()) {
            interfaceMap.put(className, new HashSet<>(interfaceNames));
        }
        for (JavaCG2ClassMetadata.JavaCG2MethodMetadata method : classMetadata.getMethods()) {
            methodMap.computeIfAbsent(className, k -> new HashSet<>()).add(genMethodKey(method));
        }
        for (JavaCG2ClassMetadata.JavaCG2FieldMetadata field : classMetadata.getFields()) {
            fieldMap.computeIfAbsent(className, k -> new HashSet<>())
                    .add(field.getFieldName() + ":" + field.getFieldType());
        }
    }

    private String genMethodKey(JavaCG2ClassMetadata.JavaCG2MethodMetadata method) {
        StringBuilder sb = new StringBuilder(method.getMethodName()).append('(');
        List<String> argumentTypes = method.getArgumentTypes();
        for (int i = 0; i < argumentTypes.size(); i++) {
            if (i > 0) {
                sb.append(',');
            }
            sb.append(argumentTypes.get(i));
        }
        sb.append(')').append('|').append(method.getReturnType());
        return sb.toString();
    }

    private static class CachedIndex {
        private final long lastModified;
        private final CompatibilityBaselineIndex index;

        private CachedIndex(long lastModified, CompatibilityBaselineIndex index) {
            this.lastModified = lastModified;
            this.index = index;
        }
    }
}