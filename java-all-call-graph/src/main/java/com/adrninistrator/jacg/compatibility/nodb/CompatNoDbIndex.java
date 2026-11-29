package com.adrninistrator.jacg.compatibility.nodb;

import com.adrninistrator.jacg.common.DC;
import com.adrninistrator.jacg.common.enums.DbTableInfoEnum;
import com.adrninistrator.jacg.compatibility.CompatibilityCriticalAnnotationEnum;
import com.adrninistrator.jacg.compatibility.CompatibilityPriorityEnum;
import com.adrninistrator.jacg.compatibility.CompatibilityRiskRuleEnum;
import com.adrninistrator.jacg.compatibility.JarKindEnum;
import com.adrninistrator.jacg.compatibility.ProjectClassExpression;
import com.adrninistrator.jacg.compatibility.ProjectClassJudge;
import com.adrninistrator.jacg.el.manager.ElManager;
import com.adrninistrator.jacg.util.JACGClassMethodUtil;
import com.adrninistrator.javacg2.common.enums.JavaCG2CallTypeEnum;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.BufferedReader;
import java.io.File;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.sql.Connection;
import java.sql.DriverManager;
import java.sql.ResultSet;
import java.sql.Statement;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashSet;
import java.util.LinkedList;
import java.util.List;
import java.util.Map;
import java.util.Queue;
import java.util.Set;
import java.util.stream.Stream;

/**
 * 兼容性检查的“无主库”索引。
 *
 * <p>直接读取 javacg2 解析产物 + JDK 环境库，在内存中建立类/方法/字段/继承/引用索引，
 * 用于方法级兼容性检查与 MCP 查询，不依赖完整方法级主库。
 *
 * <p>当前实现覆盖：
 * b.1 类缺失、b.2 方法缺失、b.3 编译器产物、c.1 字段所在类缺失、c.2 字段缺失、c.3 常量内联，
 * 以及依赖链/优先级（含可选关注范围表达式）。
 *
 * <p>本类不写结果文件；结果文件输出与 server 接线在后续实现。
 */
public class CompatNoDbIndex {

    private static final Logger logger = LoggerFactory.getLogger(CompatNoDbIndex.class);

    private static final String JDBC_SUFFIX = ";MODE=MySQL;DATABASE_TO_LOWER=TRUE;CASE_INSENSITIVE_IDENTIFIERS=TRUE" +
            ";INIT=CREATE SCHEMA IF NOT EXISTS jacg\\;SET SCHEMA jacg;ACCESS_MODE_DATA=r";

    private static final Set<String> EXISTS_CALL_TYPES = new HashSet<>(JavaCG2CallTypeEnum.getExistsInstructionList());
    private static final Set<String> SIGNATURE_POLYMORPHIC_CLASS_NAME_SET = new HashSet<>(java.util.Arrays.asList(
            "java.lang.invoke.VarHandle", "java.lang.invoke.MethodHandle"));

    private final File parserOutputDir;
    private final File envDbPath;
    private final int maxTraceDepth;
    private final ElManager elManager;

    private final Map<String, String> fullToUnique = new HashMap<>();
    private final Map<String, String> uniqueToFull = new HashMap<>();
    private final Set<String> classSet = new HashSet<>();
    // 已定义类（class_info + dup_class_info + 环境库）完整类名集合，用于类存在性判定（与 DB 逐库查询语义一致）
    private final Set<String> definedFullClassNameSet = new HashSet<>(1 << 17);
    // class_name 表语义包含 class_info + class_reference；仅被引用的类也参与唯一类名判定
    private final Set<String> allReferencedFullClassNames = new HashSet<>(1 << 17);
    private final Set<String> projectClasses = new LinkedHashSet<>();
    private final Map<String, String> classJarPathMap = new HashMap<>();
    private final Map<String, String> classPathMap = new HashMap<>();
    private final Map<Integer, String> jarPathMap = new HashMap<>();
    // jar 类型（J/D/JIJ/FJ）与内嵌 jar 路径，用于 war/spring boot 等构建方式的项目类判定
    private final Map<Integer, String> jarTypeMap = new HashMap<>();
    private final Map<Integer, String> innerJarPathMap = new HashMap<>();

    private final Set<String> methodDefSet = new HashSet<>();
    private final Map<String, Integer> methodAccessFlagsMap = new HashMap<>();
    private final Map<String, List<String>> sameNameDetailsMap = new HashMap<>();
    private final Set<String> sameNameMethodSet = new HashSet<>();
    private final Set<String> sameSimpleNameMethodSet = new HashSet<>();
    // 唯一类名:方法名 -> 完整方法|返回类型集合（供 query_method，含被解析 jar 与环境库）
    private final Map<String, Set<String>> methodInfoBySimpleKey = new HashMap<>();
    // 被解析 jar 中方法定义的方法HASH集合（与主库 method_info.method_hash 口径一致，供 includeNotInJar 去重）
    private final Set<String> parsedMethodHashSet = new HashSet<>();
    // 存在同名类的简单类名（query_4callee/query_4caller 简单名输入需报错提示）
    private final Set<String> duplicateSimpleClassNameSet = new HashSet<>();
    // 仅被解析类（主库 class_name 表口径）的完整类名 -> 唯一类名 / 唯一类名集合 / 同名简单类名集合
    private final Map<String, String> parsedFullToUnique = new HashMap<>();
    private final Set<String> parsedUniqueNames = new HashSet<>();
    private final Set<String> parsedDuplicateSimpleNames = new HashSet<>();

    private final Set<String> fieldDefSet = new HashSet<>();
    // 唯一类名 -> 类访问标志（二进制契约检查）
    private final Map<String, Integer> classAccessFlagsMap = new HashMap<>(1 << 17);
    private final Map<String, List<String>> upwardMap = new HashMap<>();
    // 唯一类名 -> (父类/接口唯一类名 -> 继承类型 e/i)，用于识别 class/interface 类型变化
    private final Map<String, Map<String, String>> upwardTypeMap = new HashMap<>(1 << 16);
    private final Set<String> duplicateClassNameSet = new HashSet<>();
    private final Map<String, List<String>> forwardRefMap = new HashMap<>();
    private final Map<String, List<String>> reverseRefMap = new HashMap<>();

    private final FileUpstreamTracer tracer = new FileUpstreamTracer();

    private boolean loaded = false;

    // callerFullMethod|returnType -> catch 守护的 try 区间（method_catch.txt）
    private final Map<String, List<CatchGuard>> catchGuardMap = new HashMap<>();

    private static final Set<String> CATCH_GUARD_EXCEPTION_TYPE_SET = new HashSet<>(java.util.Arrays.asList(
            "java.lang.ClassNotFoundException",
            "java.lang.NoClassDefFoundError",
            "java.lang.LinkageError"));

    // 查询模式：只加载 MCP 查询所需数据（类名唯一性、方法定义/哈希），跳过检查专用的字段/继承/引用/追溯数据，降低堆占用
    private final boolean queryMode;

    // 是否保留 MCP 查询专用数据（methodInfoBySimpleKey/parsedMethodHashSet）；纯检查且不合并查询索引时可关闭
    private final boolean retainQueryData;

    // 类级模式：只加载类存在性/类引用/向上追溯，跳过 method_info/field_info/extends 等（类级检查用）
    private final boolean classLevelMode;

    // 项目类范围表达式（为空时使用内置结构识别）
    private ProjectClassExpression projectClassExpression;

    public void setProjectClassExpression(ProjectClassExpression projectClassExpression) {
        this.projectClassExpression = projectClassExpression;
    }

    public CompatNoDbIndex(File parserOutputDir, File envDbPath,
                           int maxTraceDepth, ElManager elManager) {
        this(parserOutputDir, envDbPath, maxTraceDepth, elManager, false, true);
    }

    public CompatNoDbIndex(File parserOutputDir, File envDbPath,
                           int maxTraceDepth, ElManager elManager, boolean queryMode) {
        this(parserOutputDir, envDbPath, maxTraceDepth, elManager, queryMode, true);
    }

    /**
     * @param retainQueryData 是否保留 MCP 查询所需的方法信息（methodInfoBySimpleKey/parsedMethodHashSet）；
     *                        纯检查模式且不合并构建查询索引时可传 false，降低堆占用
     */
    public CompatNoDbIndex(File parserOutputDir, File envDbPath,
                           int maxTraceDepth, ElManager elManager, boolean queryMode, boolean retainQueryData) {
        this(parserOutputDir, envDbPath, maxTraceDepth, elManager, queryMode, retainQueryData, false);
    }

    /**
     * @param classLevelMode 类级模式：跳过 method_info/field_info/extends 等加载，仅保留类存在性/类引用/向上追溯
     */
    public CompatNoDbIndex(File parserOutputDir, File envDbPath,
                           int maxTraceDepth, ElManager elManager, boolean queryMode, boolean retainQueryData,
                           boolean classLevelMode) {
        this.parserOutputDir = parserOutputDir;
        this.envDbPath = envDbPath;
        this.maxTraceDepth = maxTraceDepth;
        this.elManager = elManager;
        this.queryMode = queryMode;
        this.retainQueryData = retainQueryData;
        this.classLevelMode = classLevelMode;
    }

    public synchronized void load() throws Exception {
        if (loaded) {
            return;
        }
        long start = System.currentTimeMillis();
        loadJarInfo();
        // 先统计 main+env 的 class，确定唯一类名（简单名；重复同名类用完整名）
        List<String[]> classRows = new ArrayList<>();
        loadClassRows(new File(parserOutputDir, "class_info.txt"), classRows);
        loadClassRows(new File(parserOutputDir, "dup_class_info.txt"), classRows);
        int parsedRowCount = classRows.size();
        loadEnvClassRows(classRows);
        // 仅被解析类的唯一类名语义（与主库 class_name 表一致：唯一简单名用简单名，同名类用完整类名）
        Map<String, Integer> parsedSimpleCount = new HashMap<>();
        for (int i = 0; i < parsedRowCount; i++) {
            parsedSimpleCount.merge(simpleClassName(classRows.get(i)[0]), 1, Integer::sum);
        }
        for (int i = 0; i < parsedRowCount; i++) {
            String full = classRows.get(i)[0];
            String simple = simpleClassName(full);
            int count = parsedSimpleCount.getOrDefault(simple, 1);
            String unique = count > 1 ? full : simple;
            parsedFullToUnique.put(full, unique);
            parsedUniqueNames.add(unique);
            if (count > 1) {
                parsedDuplicateSimpleNames.add(simple);
            }
        }
        // 主库 class_name 表由 class_info + class_reference 组成：仅被引用的类也参与“同名类”判定，
// 否则唯一类名/向上追溯 tie-break 与 DB 路径不一致（2026-11-07 新增 field/method 类型引用后暴露）
        loadAllReferencedClassNames();
        Map<String, Integer> simpleCount = new HashMap<>();
        // 与主库 class_name 表一致：只统计 class_reference 中出现的类（不含 class_info/dup/env）
        for (String full : allReferencedFullClassNames) {
            simpleCount.merge(simpleClassName(full), 1, Integer::sum);
        }
        for (Map.Entry<String, Integer> entry : simpleCount.entrySet()) {
            if (entry.getValue() > 1) {
                duplicateSimpleClassNameSet.add(entry.getKey());
            }
        }
        for (String[] row : classRows) {
            String full = row[0];
            String unique = simpleCount.getOrDefault(simpleClassName(full), 0) > 1 ? full : simpleClassName(full);
            fullToUnique.put(full, unique);
            uniqueToFull.putIfAbsent(unique, full);
        }
        for (String full : allReferencedFullClassNames) {
            String unique = simpleCount.getOrDefault(simpleClassName(full), 0) > 1 ? full : simpleClassName(full);
            fullToUnique.putIfAbsent(full, unique);
            uniqueToFull.putIfAbsent(unique, full);
        }
        for (String[] row : classRows) {
            String full = row[0];
            definedFullClassNameSet.add(full);
            String unique = fullToUnique.get(full);
            classSet.add(unique);
            if (!queryMode) {
                if (!"-1".equals(row[1])) {
                    classJarPathMap.put(unique, jarPathMap.getOrDefault(parseInt(row[1]), ""));
                }
                if (row.length > 3 && row[3] != null) {
                    classAccessFlagsMap.put(unique, parseInt(row[3]));
                }
            }
        }
        if (!queryMode) {
            for (String[] row : classRows) {
                if (isProjectClass(row[0], row[1], row[2])) {
                    projectClasses.add(fullToUnique.get(row[0]));
                }
            }
        }
        if (!classLevelMode) {
            loadMethodInfo();
        }
        if (!queryMode) {
            if (!classLevelMode) {
                loadClassPaths();
                loadFieldInfo();
                loadExtends();
                loadDuplicateClassNames();
                loadMethodCatch();
            }
            loadClassReferences();
            tracer.init(forwardRefMap, reverseRefMap, projectClasses);
            tracer.precompute(projectClasses);
        }
        loaded = true;
        logger.info("兼容性无主库索引加载完成，queryMode={} class={} method={} field={} projectClass={} 耗时 {}ms",
                queryMode, classSet.size(), methodDefSet.size(), fieldDefSet.size(), projectClasses.size(),
                System.currentTimeMillis() - start);
    }

    /**
     * 检查完成后释放检查专用数据，保留 MCP 查询所需结构（供检查+查询合并模式复用同一索引）。
     * <p>
     * 保留：类名唯一性映射（fullToUnique/uniqueToFull/classSet/duplicateSimpleClassNameSet）、方法定义（methodInfoBySimpleKey）、
     * 被解析方法 HASH（parsedMethodHashSet）、jar 序号映射。
     * 释放：字段/继承/类引用/追溯/检查缓存等（查询不使用）。
     */
    public synchronized void slimForQuery() {
        methodDefSet.clear();
        methodAccessFlagsMap.clear();
        sameNameDetailsMap.clear();
        sameNameMethodSet.clear();
        sameSimpleNameMethodSet.clear();
        fieldDefSet.clear();
        upwardMap.clear();
        upwardTypeMap.clear();
        classAccessFlagsMap.clear();
        duplicateClassNameSet.clear();
        forwardRefMap.clear();
        reverseRefMap.clear();
        projectClasses.clear();
        classJarPathMap.clear();
        classPathMap.clear();
        methodCheckCache.clear();
        fieldCheckCache.clear();
        tracer.clear();
        logger.info("无主库索引已切换为查询模式（释放检查专用数据），保留 class={} methodInfoKey={} parsedHash={}",
                classSet.size(), methodInfoBySimpleKey.size(), parsedMethodHashSet.size());
    }

    public CompatScanResult scan() throws Exception {
        load();
        long start = System.currentTimeMillis();
        CompatScanResult result = new CompatScanResult();
        scanMethodCalls(new File(parserOutputDir, "method_call.txt"), result);
        scanFieldUsages(new File(parserOutputDir, "field_usage_other.txt"), result);
        logger.info("兼容性无主库扫描完成，missingClass={} missingMethod={} compilerMethod={} missingFieldClass={} missingField={} compilerField={} 耗时 {}ms",
                result.getMissingClassSet().size(), result.getMissingMethodSet().size(), result.getCompilerMethodSet().size(),
                result.getMissingFieldClassSet().size(), result.getMissingFieldSet().size(), result.getCompilerFieldSet().size(),
                System.currentTimeMillis() - start);
        return result;
    }

    public boolean classExists(String className) {
        // 与 DB 路径一致：按完整类名在“已定义类”中判定（环境库 + 被解析类）
        return definedFullClassNameSet.contains(className) || isPrimitiveOrArray(className);
    }

    /**
     * 判断类是否被实际定义（class_info/dup_class_info/环境库），而不是仅出现在 class_reference 中。
     * 用于 D9：区分“类未定义”与“类存在但无调用边”。
     */
    public boolean isClassDefined(String className) {
        if (className == null) {
            return false;
        }
        if (classExists(className)) {
            return true;
        }
        String unique = uniqueNameForDb(className);
        String full = uniqueToFull.get(unique);
        return full != null && classExists(full);
    }

    /**
     * 判断类是否出现在 class_reference 中（class_name 口径包含 class_info + class_reference）
     * 用于区分“类仅被引用”与“类完全不存在”
     */
    public boolean isClassReferenced(String className) {
        if (className == null) {
            return false;
        }
        if (allReferencedFullClassNames.contains(className)) {
            return true;
        }
        String unique = uniqueNameForDb(className);
        String full = uniqueToFull.get(unique);
        return full != null && allReferencedFullClassNames.contains(full);
    }

    public boolean methodExists(String className, String methodWithArgs, String returnType) {
        String unique = fullToUnique.getOrDefault(className, className);
        String key = unique + ":" + methodWithArgs + "|" + returnType;
        Boolean cached = methodCheckCache.get(key);
        if (cached != null) {
            return cached;
        }
        boolean exists = checkMember(unique, key, methodDefSet, true);
        methodCheckCache.put(key, exists);
        return exists;
    }

    public boolean fieldExists(String className, String fieldName, String fieldType) {
        String unique = fullToUnique.getOrDefault(className, className);
        String key = unique + ":" + fieldName + ":" + fieldType;
        Boolean cached = fieldCheckCache.get(key);
        if (cached != null) {
            return cached;
        }
        boolean exists = checkMember(unique, key, fieldDefSet, false);
        fieldCheckCache.put(key, exists);
        return exists;
    }

    public List<String> trace(String className) {
        return tracer.trace(fullToUnique.getOrDefault(className, className), uniqueToFull);
    }

    public String uniqueClassName(String fullClassName) {
        return fullToUnique.getOrDefault(fullClassName, fullClassName);
    }

    public Set<String> getMethodInfoSet(String className, String methodName) {
        return methodInfoBySimpleKey.getOrDefault(uniqueNameForDb(className) + ":" + methodName,
                Collections.emptySet());
    }

    /**
     * 查询被解析 jar 中定义的方法（供 query_method 的 inParsedJar=true）。
     * 元素格式：完整方法|返回类型。
     * <p>
     * 复用 methodInfoBySimpleKey（含环境库方法）并按 parsedMethodHashSet 过滤，避免重复保存字符串。
     */
    public Set<String> getParsedMethodInfoSet(String className, String methodName) {
        Set<String> all = methodInfoBySimpleKey.getOrDefault(uniqueNameForDb(className) + ":" + methodName,
                Collections.emptySet());
        if (all.isEmpty() || parsedMethodHashSet.isEmpty()) {
            return Collections.emptySet();
        }
        Set<String> result = new LinkedHashSet<>();
        for (String info : all) {
            int sep = info.lastIndexOf('|');
            String fullMethod = sep >= 0 ? info.substring(0, sep) : info;
            String returnType = sep >= 0 ? info.substring(sep + 1) : "";
            if (isParsedMethod(fullMethod, returnType)) {
                result.add(info);
            }
        }
        return result;
    }

    /**
     * 判断完整方法+返回类型是否为被解析 jar 中的方法定义（与主库 method_info 的 method_hash 口径一致）。
     */
    public boolean isParsedMethod(String fullMethod, String returnType) {
        if (fullMethod == null || returnType == null || returnType.isEmpty()) {
            return false;
        }
        String methodHash = JACGClassMethodUtil.genMethodHashWithLen(fullMethod, returnType);
        return methodHash != null && parsedMethodHashSet.contains(methodHash);
    }

    /**
     * 与主库 querySimpleClassName 口径一致：简单类名存在同名类时返回完整类名，否则返回简单类名；
     * 不要求类已在类表中（供结果文件排序、method_call 键构造）。
     */
    public String uniqueNameForDb(String className) {
        if (className == null) {
            return "";
        }
        // 优先使用 class_info + class_reference 的完整映射（与主库 class_name 表一致）
        String unique = fullToUnique.get(className);
        if (unique != null) {
            return unique;
        }
        String simple = simpleClassName(className);
        return parsedDuplicateSimpleNames.contains(simple) ? className : simple;
    }

    /**
     * 按 MCP query_unique_class_name 口径查询唯一类名：不存在返回 null；
     * 同名类返回完整类名；唯一类返回简单类名（仅覆盖被解析 jar 中的类，与主库 class_name 表一致）。
     */
    public String queryUniqueClassName(String className) {
        if (className == null) {
            return null;
        }
        if (className.contains(".")) {
            return parsedFullToUnique.get(className);
        }
        return parsedUniqueNames.contains(className) ? className : null;
    }

    /**
     * 简单类名是否存在同名类（query_4callee/query_4caller 简单名输入需报错）。
     */
    public boolean isDuplicateSimpleClassName(String simpleClassName) {
        return simpleClassName != null && parsedDuplicateSimpleNames.contains(simpleClassName);
    }

    public String getClassJarPath(String fullClassName) {
        return classJarPathMap.getOrDefault(uniqueClassName(fullClassName), "");
    }

    /**
     * 判断指定类是否为项目类（应用 jar，按 project_class_scope 表达式/内置结构识别）
     *
     * @param fullClassName 完整类名
     * @return true: 项目类
     */
    public boolean isAppClass(String fullClassName) {
        String unique = uniqueClassName(fullClassName);
        return unique != null && projectClasses.contains(unique);
    }

    // ---------------- 二进制契约检查使用 ----------------

    public Set<String> getProjectClasses() {
        return Collections.unmodifiableSet(projectClasses);
    }

    public String getFullClassNameByUnique(String uniqueClassName) {
        return uniqueToFull.get(uniqueClassName);
    }

    public Map<String, Integer> getClassAccessFlagsMap() {
        return Collections.unmodifiableMap(classAccessFlagsMap);
    }

    public Map<String, List<String>> getUpwardMap() {
        return Collections.unmodifiableMap(upwardMap);
    }

    public Map<String, Map<String, String>> getUpwardTypeMap() {
        return Collections.unmodifiableMap(upwardTypeMap);
    }

    public Set<String> getMethodDefKeys() {
        return Collections.unmodifiableSet(methodDefSet);
    }

    public Map<String, Integer> getMethodAccessFlagsMap() {
        return Collections.unmodifiableMap(methodAccessFlagsMap);
    }

    public String getClassPathInJar(String fullClassName) {
        return classPathMap.getOrDefault(uniqueClassName(fullClassName), "");
    }

    public String getJarPath(int jarNum) {
        return jarPathMap.getOrDefault(jarNum, "");
    }

    public String getJarType(int jarNum) {
        return jarTypeMap.getOrDefault(jarNum, "");
    }

    public String getInnerJarPath(int jarNum) {
        return innerJarPathMap.getOrDefault(jarNum, "");
    }

    /**
     * 生成编译器产物噪音原因；非噪音返回 null。
     */
    public String genCompilerProductReason(String calleeClassName, String methodWithArgs, String returnType) {
        if (calleeClassName != null && calleeClassName.contains("$$")) {
            return "被调用方法为动态代理生成类方法（类名含$$，运行时生成，静态解析天然不可见）";
        }
        String methodName = methodNameOnly(methodWithArgs);
        if (isSyntheticMethodName(methodName)) {
            return "被调用方法为编译器合成方法（access$/lambda$前缀，跨版本重编译后形态变化属预期）";
        }
        if (("values".equals(methodName) || "valueOf".equals(methodName)) && isSubClass(calleeClassName, "java.lang.Enum")) {
            return "被调用方法为枚举编译器合成方法（values/valueOf），类存在且仍为枚举，疑似签名匹配差异";
        }
        List<String> details = sameNameDetailsMap.get(uniqueClassName(calleeClassName) + ":" + methodName);
        if (details != null && !details.isEmpty()) {
            List<String> sorted = new ArrayList<>(details);
            Collections.sort(sorted);
            return "被调用方法疑似桥接方法签名差异（同类存在同名方法，泛型擦除导致精确匹配失败），同类同名方法: "
                    + String.join("、", sorted);
        }
        return null;
    }

    private boolean isSubClass(String child, String parent) {
        if (child == null || parent == null) {
            return false;
        }
        String childUnique = uniqueClassName(child);
        String parentUnique = uniqueClassName(parent);
        Set<String> visited = new HashSet<>();
        Queue<String> queue = new ArrayDeque<>();
        queue.offer(childUnique);
        visited.add(childUnique);
        while (!queue.isEmpty()) {
            String current = queue.poll();
            List<String> upwardList = upwardMap.get(current);
            if (upwardList == null) {
                continue;
            }
            for (String upward : upwardList) {
                if (upward.equals(parentUnique)) {
                    return true;
                }
                if (visited.add(upward)) {
                    queue.offer(upward);
                }
            }
        }
        return false;
    }

    public String entryMatchResult(List<String> chain) {
        if (chain == null || chain.isEmpty()) {
            return "链空";
        }
        if (elManager == null || !elManager.checkExistsJCCEntryExpression()) {
            return "未配置";
        }
        return elManager.checkEntryJCCClassMatch(chain.get(0)) ? "满足" : "不满足";
    }

    public CompatibilityPriorityEnum classify(String erClassName, String eeClassName, boolean tracedToProject) {
        if (CompatibilityCriticalAnnotationEnum.match(eeClassName)) {
            return CompatibilityPriorityEnum.P1;
        }
        if (CompatibilityRiskRuleEnum.matchRule(eeClassName) != null) {
            return CompatibilityPriorityEnum.P0;
        }
        if (elManager != null && elManager.checkExistsJCCFocusExpression()) {
            if (elManager.checkFocusJCCClassReference(erClassName, eeClassName)) {
                return CompatibilityPriorityEnum.P2;
            }
            return tracedToProject ? CompatibilityPriorityEnum.P2B : CompatibilityPriorityEnum.FILTERED;
        }
        return tracedToProject ? CompatibilityPriorityEnum.P2B : CompatibilityPriorityEnum.P3;
    }

    private final Map<String, Boolean> methodCheckCache = new HashMap<>();
    private final Map<String, Boolean> fieldCheckCache = new HashMap<>();

    private boolean checkMember(String className, String key, Set<String> defSet, boolean objectFallback) {
        if (defSet.contains(key)) {
            return true;
        }
        Set<String> visited = new HashSet<>();
        Queue<String> queue = new ArrayDeque<>();
        queue.offer(className);
        visited.add(className);
        while (!queue.isEmpty()) {
            String current = queue.poll();
            List<String> upwardList = upwardMap.get(current);
            if (upwardList == null) {
                continue;
            }
            for (String upward : upwardList) {
                String normalized = fullToUnique.getOrDefault(upward, upward);
                if (normalized == null || !visited.add(normalized)) {
                    continue;
                }
                String candidate = normalized + key.substring(key.indexOf(':'));
                if (defSet.contains(candidate)) {
                    return true;
                }
                queue.offer(normalized);
            }
        }
        if (objectFallback && !"java.lang.Object".equals(className)) {
            String objectUnique = fullToUnique.getOrDefault("java.lang.Object", "java.lang.Object");
            return defSet.contains(objectUnique + key.substring(key.indexOf(':')));
        }
        return false;
    }

    private void scanMethodCalls(File file, CompatScanResult result) throws Exception {
        try (Stream<String> lines = Files.lines(file.toPath(), StandardCharsets.UTF_8)) {
            lines.forEach(line -> {
                String[] columns = line.split("\t", -1);
                if (columns.length < 9) {
                    return;
                }
                String calleeWithType = columns[3];
                int typeEnd = calleeWithType.indexOf(')');
                String callType = typeEnd > 1 ? calleeWithType.substring(1, typeEnd) : "";
                if (!EXISTS_CALL_TYPES.contains(callType)) {
                    return;
                }
                String calleeFull = typeEnd >= 0 ? calleeWithType.substring(typeEnd + 1) : calleeWithType;
                String[] calleeParsed = parseMethod(calleeFull);
                String[] callerParsed = parseMethod(columns[2]);
                if (calleeParsed == null || callerParsed == null) {
                    return;
                }
                String calleeClass = calleeParsed[0];
                if (!calleeParsed[1].startsWith("<") && (isParseIgnoreMethod(calleeParsed[1])
                        || SIGNATURE_POLYMORPHIC_CLASS_NAME_SET.contains(calleeClass))) {
                    return;
                }
                if (!classExists(calleeClass)) {
                    result.missingClassSet.add(calleeClass);
                    return;
                }
                if (calleeParsed[1].startsWith("<")) {
                    // <clinit> 不纳入；<init> 参与桥接/签名差异判定（b.3 存在构造方法签名差异）
                    if ("<init>".equals(methodNameOnly(calleeParsed[1]))
                            && !methodExists(calleeClass, calleeParsed[1], columns[8])
                            && sameNameMethodSet.contains(fullToUnique.getOrDefault(calleeClass, calleeClass) + ":<init>")) {
                        result.compilerMethodSet.add(calleeClass + ":" + calleeParsed[1]);
                    }
                    return;
                }
                if (methodExists(calleeClass, calleeParsed[1], columns[8])) {
                    return;
                }
                String methodName = methodNameOnly(calleeParsed[1]);
                if (isSyntheticMethodName(methodName)
                        || sameNameMethodSet.contains(fullToUnique.getOrDefault(calleeClass, calleeClass) + ":" + methodName)
                        || (duplicateClassNameSet.contains(calleeClass)
                        && hasSimpleNameMethod(calleeClass, methodName))) {
                    result.compilerMethodSet.add(calleeClass + ":" + calleeParsed[1]);
                } else {
                    result.missingMethodSet.add(calleeClass + ":" + calleeParsed[1]);
                }
            });
        }
    }

    private void scanFieldUsages(File file, CompatScanResult result) throws Exception {
        try (Stream<String> lines = Files.lines(file.toPath(), StandardCharsets.UTF_8)) {
            lines.forEach(line -> {
                String[] columns = line.split("\t", -1);
                if (columns.length < 7) {
                    return;
                }
                String fieldClass = columns[4];
                String fieldName = columns[5];
                String fieldType = columns[6];
                if (!classExists(fieldClass)) {
                    result.missingFieldClassSet.add(fieldClass);
                    return;
                }
                if (fieldExists(fieldClass, fieldName, fieldType)) {
                    return;
                }
                if (isConstantInlineSuspect(fieldName, fieldType, "1".equals(columns[2]))) {
                    result.compilerFieldSet.add(fieldClass + ":" + fieldName);
                } else {
                    result.missingFieldSet.add(fieldClass + ":" + fieldName);
                }
            });
        }
    }

    private void loadJarInfo() throws Exception {
        File file = new File(parserOutputDir, "jar_info.txt");
        if (!file.isFile()) {
            return;
        }
        forEachLine(file, line -> {
            String[] columns = line.split("\t", -1);
            if (columns.length >= 3) {
                // 全部类型（J/D/JIJ/FJ）均保留：war/spring boot 的内嵌依赖需要按类型与 innerJarPath 判定
                int jarNum = parseInt(columns[1]);
                jarPathMap.put(jarNum, columns[2]);
                jarTypeMap.put(jarNum, columns[0]);
                innerJarPathMap.put(jarNum, columns.length > 3 ? columns[3] : "");
            }
        });
    }

    private void loadClassRows(File file, List<String[]> rows) throws Exception {
        if (!file.isFile()) {
            return;
        }
        forEachLine(file, line -> {
            String[] columns = line.split("\t", -1);
            if (columns.length >= 5) {
                // full, jarNum, classPath, accessFlags
                rows.add(new String[]{columns[0], columns[3], columns[4], columns[1]});
            }
        });
    }

    private void loadEnvClassRows(List<String[]> rows) throws Exception {
        if (envDbPath == null || !new File(envDbPath.getAbsolutePath() + ".mv.db").isFile()) {
            return;
        }
        Class.forName("org.h2.Driver");
        try (Connection connection = DriverManager.getConnection(
                "jdbc:h2:file:" + envDbPath.getAbsolutePath() + JDBC_SUFFIX, "", "");
             Statement st = connection.createStatement();
             ResultSet rs = st.executeQuery("select " + DC.CI_CLASS_NAME + ", " + DC.CI_ACCESS_FLAGS + " from " +
                         DbTableInfoEnum.DTIE_CLASS_INFO.getTableName("", ""))) {
            while (rs.next()) {
                rows.add(new String[]{rs.getString(1), "-1", "", String.valueOf(rs.getInt(2))});
            }
        }
    }

    private void loadClassPaths() throws Exception {
        File file = new File(parserOutputDir, "class_info.txt");
        if (!file.isFile()) {
            return;
        }
        forEachLine(file, line -> {
            String[] columns = line.split("\t", -1);
            if (columns.length >= 5) {
                classPathMap.put(fullToUnique.getOrDefault(columns[0], columns[0]), columns[4]);
            }
        });
    }

    private void loadMethodInfo() throws Exception {
        loadMethodInfoFile(new File(parserOutputDir, "method_info.txt"));
        // 查询模式不需要环境库方法定义（query_method 只返回被解析 jar 的方法；外部库方法由 method_call 提供）
        if (!queryMode && envDbPath != null && new File(envDbPath.getAbsolutePath() + ".mv.db").isFile()) {
            Class.forName("org.h2.Driver");
            try (Connection connection = DriverManager.getConnection(
                    "jdbc:h2:file:" + envDbPath.getAbsolutePath() + JDBC_SUFFIX, "", "");
                 Statement st = connection.createStatement();
                 ResultSet rs = st.executeQuery("select " + DC.MI_FULL_METHOD + ", " + DC.MI_RETURN_TYPE + ", "
                         + DC.MI_RETURN_ARRAY_DIMENSIONS + ", " + DC.MI_ACCESS_FLAGS + " from "
                         + DbTableInfoEnum.DTIE_METHOD_INFO.getTableName("", ""))) {
                while (rs.next()) {
                    addMethodInfo(rs.getString(1), withArrayDimensions(rs.getString(2), rs.getString(3)), rs.getInt(4));
                }
            }
        }
    }

    private void loadMethodInfoFile(File file) throws Exception {
        if (!file.isFile()) {
            return;
        }
        forEachLine(file, line -> {
            String[] columns = line.split("\t", -1);
            if (columns.length >= 4) {
                String returnType = withArrayDimensions(columns[2], columns[3]);
                addMethodInfo(columns[0], returnType, parseInt(columns[1]));
                if (retainQueryData) {
                    String methodHash = JACGClassMethodUtil.genMethodHashWithLen(columns[0], returnType);
                    if (methodHash != null) {
                        parsedMethodHashSet.add(methodHash);
                    }
                }
            }
        });
    }

    private void addMethodInfo(String fullMethod, String returnType, int accessFlags) {
        String[] parsed = parseMethod(fullMethod);
        if (parsed == null) {
            return;
        }
        String unique = fullToUnique.getOrDefault(parsed[0], parsed[0]);
        String methodName = methodNameOnly(parsed[1]);
        if (!queryMode) {
            String key = unique + ":" + parsed[1] + "|" + returnType;
            methodDefSet.add(key);
            methodAccessFlagsMap.put(key, accessFlags);
            sameNameMethodSet.add(unique + ":" + methodName);
            sameSimpleNameMethodSet.add(simpleClassName(parsed[0]) + ":" + methodName);
            sameNameDetailsMap.computeIfAbsent(unique + ":" + methodName, k -> new ArrayList<>())
                    .add(fullMethod + ":" + returnType);
        }
        // 方法信息键与主库 query_method 口径一致（唯一类名按 class_name 表语义）
        if (retainQueryData) {
            methodInfoBySimpleKey.computeIfAbsent(uniqueNameForDb(parsed[0]) + ":" + methodName, k -> new LinkedHashSet<>())
                    .add(fullMethod + "|" + returnType);
        }
    }

    private void loadFieldInfo() throws Exception {
        loadFieldInfoFile(new File(parserOutputDir, "field_info.txt"));
        if (envDbPath != null && new File(envDbPath.getAbsolutePath() + ".mv.db").isFile()) {
            Class.forName("org.h2.Driver");
            try (Connection connection = DriverManager.getConnection(
                    "jdbc:h2:file:" + envDbPath.getAbsolutePath() + JDBC_SUFFIX, "", "");
                 Statement st = connection.createStatement();
                 ResultSet rs = st.executeQuery("select " + DC.FI_CLASS_NAME + ", " + DC.FI_FIELD_NAME + ", "
                         + DC.FI_FIELD_TYPE + ", " + DC.FI_ARRAY_DIMENSIONS + " from "
                         + DbTableInfoEnum.DTIE_FIELD_INFO.getTableName("", ""))) {
                while (rs.next()) {
                    addFieldInfo(rs.getString(1), rs.getString(2), withArrayDimensions(rs.getString(3), rs.getString(4)));
                }
            }
        }
    }

    private void loadFieldInfoFile(File file) throws Exception {
        if (!file.isFile()) {
            return;
        }
        forEachLine(file, line -> {
            String[] columns = line.split("\t", -1);
            if (columns.length >= 4) {
                addFieldInfo(columns[0], columns[1], withArrayDimensions(columns[2], columns[3]));
            }
        });
    }

    private void addFieldInfo(String className, String fieldName, String fieldType) {
        String unique = fullToUnique.getOrDefault(className, className);
        fieldDefSet.add(unique + ":" + fieldName + ":" + fieldType);
    }

    private void loadExtends() throws Exception {
        loadExtendsFile(new File(parserOutputDir, "extends_impl.txt"));
        if (envDbPath != null && new File(envDbPath.getAbsolutePath() + ".mv.db").isFile()) {
            Class.forName("org.h2.Driver");
            try (Connection connection = DriverManager.getConnection(
                    "jdbc:h2:file:" + envDbPath.getAbsolutePath() + JDBC_SUFFIX, "", "");
                 Statement st = connection.createStatement();
                 ResultSet rs = st.executeQuery("select " + DC.EI_CLASS_NAME + ", " + DC.EI_UPWARD_CLASS_NAME + ", "
                         + DC.EI_TYPE + " from " + DbTableInfoEnum.DTIE_EXTENDS_IMPL.getTableName("", ""))) {
                while (rs.next()) {
                    addExtends(rs.getString(3), rs.getString(1), rs.getString(2));
                }
            }
        }
    }

    private void loadExtendsFile(File file) throws Exception {
        if (!file.isFile()) {
            return;
        }
        forEachLine(file, line -> {
            String[] columns = line.split("\t", -1);
            if (columns.length >= 4) {
                addExtends(columns[2], columns[0], columns[3]);
            }
        });
    }

    private void addExtends(String type, String className, String upwardClassName) {
        String unique = fullToUnique.getOrDefault(className, className);
        String upward = fullToUnique.getOrDefault(upwardClassName, upwardClassName);
        upwardMap.computeIfAbsent(unique, k -> new ArrayList<>()).add(upward);
        upwardTypeMap.computeIfAbsent(unique, k -> new HashMap<>()).put(upward, type);
    }

    private void loadDuplicateClassNames() throws Exception {
        File file = new File(parserOutputDir, "dup_class_info.txt");
        if (!file.isFile()) {
            return;
        }
        forEachLine(file, line -> {
            String[] columns = line.split("\t", -1);
            if (columns.length > 0) {
                duplicateClassNameSet.add(fullToUnique.getOrDefault(columns[0], columns[0]));
            }
        });
    }

    /**
     * 加载 method_catch.txt，用于给 b.1/b.2 记录追加“疑似被守护”后缀（与完整主库口径一致）
     * 列：0 fullMethod, 1 returnType, 2 catchExceptionType, 3 catchFlag, 4 tryStartLine, 5 tryEndLine,
     * 6 tryMinCallId, 7 tryMaxCallId, ...
     */
    private void loadMethodCatch() throws Exception {
        File file = new File(parserOutputDir, "method_catch.txt");
        if (!file.isFile()) {
            return;
        }
        forEachLine(file, line -> {
            String[] columns = line.split("\t", -1);
            if (columns.length < 8) {
                return;
            }
            if (!CATCH_GUARD_EXCEPTION_TYPE_SET.contains(columns[2])) {
                return;
            }
            int tryMinCallId = parseInt(columns[6]);
            int tryMaxCallId = parseInt(columns[7]);
            if (tryMinCallId <= 0 || tryMaxCallId < tryMinCallId) {
                return;
            }
            String key = columns[0] + "|" + columns[1];
            catchGuardMap.computeIfAbsent(key, k -> new ArrayList<>())
                    .add(new CatchGuard(columns[2], parseInt(columns[4]), parseInt(columns[5]), tryMinCallId, tryMaxCallId));
        });
    }

    /**
     * 生成与完整主库一致的 catch 守卫后缀；无匹配返回 null
     */
    public String genCatchGuardAnnotation(String callerFullMethod, String returnType, int callId) {
        List<CatchGuard> catchGuardList = catchGuardMap.get(callerFullMethod + "|" + returnType);
        if (catchGuardList == null || catchGuardList.isEmpty()) {
            return null;
        }
        for (CatchGuard catchGuard : catchGuardList) {
            if (callId >= catchGuard.tryMinCallId && callId <= catchGuard.tryMaxCallId) {
                return ";调用点位于catch " + catchGuard.catchExceptionType + "的try块内(源码第"
                        + catchGuard.tryStartLineNumber + "-" + catchGuard.tryEndLineNumber + "行),疑似被守护";
            }
        }
        return null;
    }

    private static class CatchGuard {
        private final String catchExceptionType;
        private final int tryStartLineNumber;
        private final int tryEndLineNumber;
        private final int tryMinCallId;
        private final int tryMaxCallId;

        private CatchGuard(String catchExceptionType, int tryStartLineNumber, int tryEndLineNumber,
                           int tryMinCallId, int tryMaxCallId) {
            this.catchExceptionType = catchExceptionType;
            this.tryStartLineNumber = tryStartLineNumber;
            this.tryEndLineNumber = tryEndLineNumber;
            this.tryMinCallId = tryMinCallId;
            this.tryMaxCallId = tryMaxCallId;
        }
    }

    // 收集 class_reference 中出现的全部类名（主库 class_name 表只由 class_reference 构建，不含 dup_class_reference）
    private void loadAllReferencedClassNames() throws Exception {
        File file = new File(parserOutputDir, "class_reference.txt");
        if (!file.isFile()) {
            return;
        }
        forEachLine(file, line -> {
            String[] columns = line.split("\t", -1);
            if (columns.length >= 2) {
                if (!columns[0].isEmpty()) {
                    allReferencedFullClassNames.add(columns[0]);
                }
                if (!columns[1].isEmpty()) {
                    allReferencedFullClassNames.add(columns[1]);
                }
            }
        });
    }

    private void loadClassReferences() throws Exception {
        loadClassReferenceFile(new File(parserOutputDir, "class_reference.txt"));
        loadClassReferenceFile(new File(parserOutputDir, "dup_class_reference.txt"));
    }

    private void loadClassReferenceFile(File file) throws Exception {
        if (!file.isFile()) {
            return;
        }
        forEachLine(file, line -> {
            String[] columns = line.split("\t", -1);
            if (columns.length < 2 || columns[0].isEmpty() || columns[1].isEmpty()) {
                return;
            }
            String from = fullToUnique.getOrDefault(columns[0], columns[0]);
            String to = fullToUnique.getOrDefault(columns[1], columns[1]);
            forwardRefMap.computeIfAbsent(from, k -> new ArrayList<>()).add(to);
            reverseRefMap.computeIfAbsent(to, k -> new ArrayList<>()).add(from);
        });
        for (List<String> list : forwardRefMap.values()) {
            java.util.Collections.sort(list);
        }
        for (List<String> list : reverseRefMap.values()) {
            java.util.Collections.sort(list);
        }
    }

    private boolean isProjectClass(String full, String jarNum, String classPath) {
        // 环境库类（jarNum=-1）不属于项目类，不能作为向上追溯的 BFS 种子
        if ("-1".equals(jarNum)) {
            return false;
        }
        int jarNumInt = parseInt(jarNum);
        JarKindEnum kind = ProjectClassJudge.judgeJarKindWithExpression(jarTypeMap.get(jarNumInt), jarPathMap.get(jarNumInt),
                innerJarPathMap.get(jarNumInt), classPath, full, projectClassExpression);
        return kind == JarKindEnum.APP_JAR;
    }

    private boolean hasSimpleNameMethod(String className, String methodName) {
        return sameSimpleNameMethodSet.contains(simpleClassName(className) + ":" + methodName);
    }

    private boolean isParseIgnoreMethod(String methodWithArgs) {
        return "hashCode()".equals(methodWithArgs) || "equals(java.lang.Object)".equals(methodWithArgs);
    }

    private boolean isSyntheticMethodName(String methodName) {
        return methodName != null && (methodName.startsWith("access$") || methodName.startsWith("lambda$"));
    }

    private boolean isConstantInlineSuspect(String fieldName, String fieldType, boolean staticAccess) {
        if (!staticAccess || fieldName == null || fieldName.isEmpty() || fieldType == null) {
            return false;
        }
        for (char c : fieldName.toCharArray()) {
            if (Character.isLowerCase(c)) {
                return false;
            }
        }
        return isPrimitive(fieldType) || fieldType.startsWith("java.lang.String");
    }

    public static boolean isPrimitive(String type) {
        return "byte".equals(type) || "short".equals(type) || "int".equals(type) || "long".equals(type)
                || "float".equals(type) || "double".equals(type) || "boolean".equals(type) || "char".equals(type)
                || "void".equals(type);
    }

    /**
     * 是否为原始类型/void 或其数组（javacg2 新增的字段/方法类型引用会包含这类值，兼容性检查不应报缺失）
     */
    public static boolean isPrimitiveOrArray(String className) {
        if (className == null) {
            return true;
        }
        // 任意数组类型都不是“类”；元素类型会单独出现在 class_reference 中（javacg2 已做数组归一化）
        if (className.endsWith("[]")) {
            return true;
        }
        return isPrimitive(className);
    }

    private String[] parseMethod(String fullMethod) {
        if (fullMethod == null) {
            return null;
        }
        int paren = fullMethod.indexOf('(');
        String base = paren >= 0 ? fullMethod.substring(0, paren) : fullMethod;
        int colon = base.lastIndexOf(':');
        if (colon <= 0) {
            return null;
        }
        String methodName = paren >= 0 ? base.substring(colon + 1) + fullMethod.substring(paren) : base.substring(colon + 1);
        return new String[]{base.substring(0, colon), methodName};
    }

    private String methodNameOnly(String methodWithArgs) {
        int paren = methodWithArgs.indexOf('(');
        return paren >= 0 ? methodWithArgs.substring(0, paren) : methodWithArgs;
    }

    private String simpleClassName(String className) {
        int dot = className.lastIndexOf('.');
        return dot >= 0 ? className.substring(dot + 1) : className;
    }

    private String withArrayDimensions(String type, String dims) {
        if (type == null) {
            return null;
        }
        int dimensions = parseInt(dims);
        int existing = 0;
        for (int i = type.length() - 2; i >= 0 && type.startsWith("[]", i); i -= 2) {
            existing++;
        }
        StringBuilder sb = new StringBuilder(type);
        for (int i = existing; i < dimensions; i++) {
            sb.append("[]");
        }
        return sb.toString();
    }

    private int parseInt(String value) {
        try {
            return Integer.parseInt(value);
        } catch (Exception ignored) {
            return 0;
        }
    }

    /*
    逐行读取解析产物（2026-11-07）：原实现使用 Files.readAllLines 将整个文件读入 List，
    method_info/class_reference 等大文件会在加载期间额外占用数百 MB 堆，3GB 堆下加剧 GC。
    改为流式逐行处理，语义与逐行遍历完全一致。
 */
private static void forEachLine(File file, LineConsumer lineConsumer) throws Exception {
        try (BufferedReader reader = Files.newBufferedReader(file.toPath(), StandardCharsets.UTF_8)) {
            String line;
            while ((line = reader.readLine()) != null) {
                lineConsumer.accept(line);
            }
        }
    }

    @FunctionalInterface
    private interface LineConsumer {
        void accept(String line) throws Exception;
    }

    /**
     * 扫描结果集合。
     */
    public static class CompatScanResult {
        private final Set<String> missingClassSet = new LinkedHashSet<>();
        private final Set<String> missingMethodSet = new LinkedHashSet<>();
        private final Set<String> compilerMethodSet = new LinkedHashSet<>();
        private final Set<String> missingFieldClassSet = new LinkedHashSet<>();
        private final Set<String> missingFieldSet = new LinkedHashSet<>();
        private final Set<String> compilerFieldSet = new LinkedHashSet<>();

        public Set<String> getMissingClassSet() {
            return missingClassSet;
        }

        public Set<String> getMissingMethodSet() {
            return missingMethodSet;
        }

        public Set<String> getCompilerMethodSet() {
            return compilerMethodSet;
        }

        public Set<String> getMissingFieldClassSet() {
            return missingFieldClassSet;
        }

        public Set<String> getMissingFieldSet() {
            return missingFieldSet;
        }

        public Set<String> getCompilerFieldSet() {
            return compilerFieldSet;
        }
    }

    /**
     * 文件版向上追溯器（唯一类名语义）。
     */
    private static class FileUpstreamTracer {
        private final Map<String, List<String>> forwardMap = new HashMap<>();
        private final Map<String, List<String>> reverseMap = new HashMap<>();
        private final Set<String> projectClasses = new HashSet<>();
        private final Set<String> reachable = new HashSet<>();
        private final Map<String, String> parentMap = new HashMap<>();

        void clear() {
            forwardMap.clear();
            reverseMap.clear();
            projectClasses.clear();
            reachable.clear();
            parentMap.clear();
        }

        void init(Map<String, List<String>> forward, Map<String, List<String>> reverse, Set<String> projectClasses) {
            forwardMap.putAll(forward);
            reverseMap.putAll(reverse);
            this.projectClasses.addAll(projectClasses);
        }

        void precompute(Set<String> projectClasses) {
            ArrayDeque<String> queue = new ArrayDeque<>();
            // 与 DB 路径一致：项目类种子按唯一类名排序，保证 BFS 父节点/链 tie-break 可复现
            List<String> sortedProjectClasses = new ArrayList<>(projectClasses);
            Collections.sort(sortedProjectClasses);
            for (String projectClass : sortedProjectClasses) {
                if (reachable.add(projectClass)) {
                    queue.offer(projectClass);
                }
            }
            while (!queue.isEmpty()) {
                String current = queue.poll();
                List<String> referenced = forwardMap.get(current);
                if (referenced == null) {
                    continue;
                }
                for (String ref : referenced) {
                    if (ref.equals(current) || !reachable.add(ref)) {
                        continue;
                    }
                    parentMap.put(ref, current);
                    queue.offer(ref);
                }
            }
        }

        List<String> trace(String referrer, Map<String, String> uniqueToFull) {
            if (!reachable.contains(referrer)) {
                return Collections.emptyList();
            }
            LinkedList<String> downPath = new LinkedList<>();
            String node = referrer;
            String nearestProject = referrer;
            while (node != null) {
                downPath.addFirst(node);
                String parent = parentMap.get(node);
                if (parent == null) {
                    nearestProject = node;
                }
                node = parent;
            }
            List<String> chain = new ArrayList<>(climbToApex(nearestProject));
            for (int i = 1; i < downPath.size(); i++) {
                chain.add(downPath.get(i));
            }
            List<String> fullChain = new ArrayList<>(chain.size());
            for (String unique : chain) {
                fullChain.add(uniqueToFull.getOrDefault(unique, unique));
            }
            return fullChain;
        }

        private List<String> climbToApex(String projectClass) {
            Map<String, String> localParent = new HashMap<>();
            Map<String, Integer> depthMap = new HashMap<>();
            ArrayDeque<String> queue = new ArrayDeque<>();
            queue.offer(projectClass);
            depthMap.put(projectClass, 0);
            String apex = projectClass;
            int apexDepth = 0;
            while (!queue.isEmpty()) {
                String current = queue.poll();
                int depth = depthMap.get(current);
                if (depth > apexDepth) {
                    apex = current;
                    apexDepth = depth;
                }
                if (depth >= 15) {
                    continue;
                }
                List<String> referencing = reverseMap.get(current);
                if (referencing == null) {
                    continue;
                }
                for (String ref : referencing) {
                    if (ref.equals(current) || depthMap.containsKey(ref) || !projectClasses.contains(ref)) {
                        continue;
                    }
                    depthMap.put(ref, depth + 1);
                    localParent.put(ref, current);
                    queue.offer(ref);
                }
            }
            LinkedList<String> chain = new LinkedList<>();
            String node = apex;
            while (node != null) {
                chain.add(node);
                node = localParent.get(node);
            }
            return chain;
        }
    }
}