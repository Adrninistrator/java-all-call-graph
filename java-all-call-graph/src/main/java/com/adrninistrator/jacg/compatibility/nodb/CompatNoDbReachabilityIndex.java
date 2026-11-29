package com.adrninistrator.jacg.compatibility.nodb;

import com.adrninistrator.jacg.compatibility.JarKindEnum;
import com.adrninistrator.jacg.compatibility.ProjectClassExpression;
import com.adrninistrator.jacg.compatibility.ProjectClassJudge;
import com.adrninistrator.javacg2.util.JavaCG2Util;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.BufferedReader;
import java.io.File;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.stream.Stream;

/**
 * 无主库可达性判定专用轻量索引（2026-11-07）
 * <p>
 * 用途：替代 focused 小库为“自动可达性判定”提供数据，避免为了判定而重新解析 jar + 写 H2：
 * - class_info/jar_info：类 → jar 路径/归属（应用入口判定）
 * - method_annotation：框架入口注解、条件装配守护注解、关键注解（框架入口/已知影响判定）
 * - method_call：callee → caller 倒排（向上 BFS 与零调用方判定）
 * <p>
 * 设计目标：只加载可达性判定所需数据（不加载字段/继承/类引用/类型字典），291 jar 实测约 19s、堆约 800MB。
 * 数据来源于已存在的方法级解析产物（parserOutputDir），不产生新的解析。
 *
 * @author adrninistrator
 * @date 2026/11/7
 */
public class CompatNoDbReachabilityIndex {
    private static final Logger logger = LoggerFactory.getLogger(CompatNoDbReachabilityIndex.class);

    private static final String FLAG_TAB = "\t";

    private final File parserOutputDir;

    // 完整方法 → 方法id、方法id → 完整方法（caller/callee 共用字典）
    private final Map<String, Integer> methodIdMap = new HashMap<>(1 << 21);
    private final List<String> methodNames = new ArrayList<>(1 << 21);

    // 类完整名 → jar 路径 / jar 归属
    private final Map<String, String> classJarPathMap = new HashMap<>(1 << 17);
    private final Map<String, JarKindEnum> classJarKindMap = new HashMap<>(1 << 17);

    // jar 序号 → 类型 / 内嵌 jar 路径（用于 war/spring boot 项目类判定）
    private final Map<Integer, String> jarTypeMap = new HashMap<>(512);
    private final Map<Integer, String> innerJarPathMap = new HashMap<>(512);

    // 项目类范围表达式（为空时使用内置结构识别）
    private ProjectClassExpression projectClassExpression;

    public void setProjectClassExpression(ProjectClassExpression projectClassExpression) {
        this.projectClassExpression = projectClassExpression;
    }

    // 方法注解索引（入口/守护/关键注解，与 NoDbQueryReachabilityDataProvider 共用解析）
    private final NoDbMethodAnnotationIndex methodAnnotationIndex;

    // callee 方向 CSR：calleeId → 调用记录下标区间；调用记录下标 → 调用记录；调用记录 → callerId
    private int[] calleeOffset;
    private int[] calleeCallIndices;
    private int[] callerOfCall;
    private int callNum;

    // 类完整名 → 该类作为 callee 的方法id（缺失类使用点查询用）
    private final Map<String, int[]> classCalleeMethodIds = new HashMap<>(1 << 17);

    private boolean loaded = false;

    public CompatNoDbReachabilityIndex(File parserOutputDir) {
        this.parserOutputDir = parserOutputDir;
        this.methodAnnotationIndex = new NoDbMethodAnnotationIndex(parserOutputDir);
    }

    public synchronized void load() throws Exception {
        if (loaded) {
            return;
        }
        long start = System.currentTimeMillis();
        loadJarInfo();
        loadClassInfo();
        buildCallerIndex();
        loaded = true;
        logger.info("无主库可达性索引加载完成：方法 {} 个，调用 {} 条，类 {} 个，耗时 {}ms",
                methodNames.size(), callNum, classJarPathMap.size(), System.currentTimeMillis() - start);
    }

    // ---------------- 查询接口 ----------------

    /**
     * 查询缺失类成员的全部使用点（callee 完整方法 → 调用方完整方法集合）
     */
    public Map<String, Set<String>> queryUsagePoints(Map<String, String> missingSimpleToFullMap) {
        Map<String, Set<String>> resultMap = new HashMap<>();
        if (JavaCG2Util.isMapEmpty(missingSimpleToFullMap)) {
            return resultMap;
        }
        Set<String> missingFullClassSet = new LinkedHashSet<>(missingSimpleToFullMap.values());
        for (String missingFullClass : missingFullClassSet) {
            int[] calleeIdArray = classCalleeMethodIds.get(missingFullClass);
            if (calleeIdArray == null) {
                continue;
            }
            for (int calleeId : calleeIdArray) {
                String calleeFullMethod = methodNames.get(calleeId);
                Set<String> callerSet = queryCallers(calleeFullMethod);
                if (callerSet.isEmpty()) {
                    continue;
                }
                resultMap.computeIfAbsent(calleeFullMethod, k -> new LinkedHashSet<>()).addAll(callerSet);
            }
        }
        return resultMap;
    }

    /**
     * 查询方法的全部调用方（callee 方向倒排，返回空集合代表零调用方）
     */
    public Set<String> queryCallers(String fullMethod) {
        Integer methodId = methodIdMap.get(fullMethod);
        if (methodId == null || calleeOffset == null) {
            return Collections.emptySet();
        }
        Set<String> result = new LinkedHashSet<>();
        for (int i = calleeOffset[methodId]; i < calleeOffset[methodId + 1]; i++) {
            result.add(methodNames.get(callerOfCall[calleeCallIndices[i]]));
        }
        return result;
    }

    /**
     * 查询使用指定注解的方法（返回 fullMethod<TAB>annotationName，供关键注解单元判定）
     */
    public List<String> queryMethodsByAnnotation(Set<String> annotationNameSet) {
        return methodAnnotationIndex.queryMethodsByAnnotation(annotationNameSet);
    }

    /**
     * 查询方法上的框架入口注解；同类兄弟方法带入口注解时也返回（与 DB 版口径一致）
     */
    public List<String> queryEntryAnnotations(String method) {
        return methodAnnotationIndex.queryEntryAnnotationsIncludingSameClass(method);
    }

    /**
     * 查询方法上的条件装配守护注解（@ConditionalOnProperty/@Profile），无匹配返回 null
     */
    public String queryConditionalGuardInfo(String method) {
        return methodAnnotationIndex.queryConditionalGuardInfo(method);
    }

    /**
     * 查询方法所属类为应用 jar 时的 jar 路径；非应用 jar / 未知类返回 null
     */
    public String queryMethodJarPath(String method) {
        String className = StringUtils.substringBefore(method, ":");
        if (classJarKindMap.get(className) != JarKindEnum.APP_JAR) {
            return null;
        }
        return classJarPathMap.get(className);
    }

    public boolean classExists(String fullClassName) {
        return classJarPathMap.containsKey(fullClassName);
    }

    public String getClassJarPath(String fullClassName) {
        return classJarPathMap.get(fullClassName);
    }

    public int getMethodNum() {
        return methodNames.size();
    }

    public int getCallNum() {
        return callNum;
    }

    // ---------------- 加载 ----------------

    private void loadJarInfo() throws Exception {
        File file = new File(parserOutputDir, "jar_info.txt");
        if (!file.isFile()) {
            return;
        }
        Map<Integer, String> jarNumPathMap = new HashMap<>(512);
        forEachLine(file, line -> {
            String[] columns = line.split(FLAG_TAB, -1);
            if (columns.length >= 3) {
                // 全部类型（J/D/JIJ/FJ）均保留：war/spring boot 的内嵌依赖需要按类型与 innerJarPath 判定
                int jarNum = Integer.parseInt(columns[1]);
                jarNumPathMap.put(jarNum, columns[2]);
                jarTypeMap.put(jarNum, columns[0]);
                innerJarPathMap.put(jarNum, columns.length > 3 ? columns[3] : "");
            }
        });
        this.jarNumPathMap = jarNumPathMap;
    }

    private Map<Integer, String> jarNumPathMap = new HashMap<>(512);

    private void loadClassInfo() throws Exception {
        File file = new File(parserOutputDir, "class_info.txt");
        if (!file.isFile()) {
            return;
        }
        forEachLine(file, line -> {
            String[] columns = line.split(FLAG_TAB, -1);
            if (columns.length < 5) {
                return;
            }
            String className = columns[0];
            int jarNum = Integer.parseInt(columns[3]);
            String jarPath = jarNumPathMap.get(jarNum);
            if (jarPath == null) {
                return;
            }
            String classPath = columns[4];
            classJarPathMap.put(className, jarPath);
            classJarKindMap.put(className, ProjectClassJudge.judgeJarKindWithExpression(jarTypeMap.get(jarNum), jarPath,
                    innerJarPathMap.get(jarNum), classPath, className, projectClassExpression));
        });
    }

    private void buildCallerIndex() throws Exception {
        File file = new File(parserOutputDir, "method_call.txt");
        if (!file.isFile()) {
            return;
        }
        IntArray calleeIds = new IntArray(1 << 22);
        IntArray callerIds = new IntArray(1 << 22);
        try (Stream<String> stream = Files.lines(file.toPath(), StandardCharsets.UTF_8)) {
            stream.forEach(line -> {
                String[] columns = line.split(FLAG_TAB, -1);
                if (columns.length < 4) {
                    return;
                }
                String callerFullMethod = columns[2];
                String calleeWithType = columns[3];
                int typeEnd = calleeWithType.indexOf(')');
                String calleeFullMethod = typeEnd >= 0 ? calleeWithType.substring(typeEnd + 1) : calleeWithType;
                if (callerFullMethod.isEmpty() || calleeFullMethod.isEmpty()) {
                    return;
                }
                int callerId = methodId(methodIdMap, methodNames, callerFullMethod);
                int calleeId = methodId(methodIdMap, methodNames, calleeFullMethod);
                calleeIds.add(calleeId);
                callerIds.add(callerId);
            });
        }
        callNum = calleeIds.size;
        buildCallerCsr(calleeIds, callerIds);
        buildClassCalleeMethodIds(calleeIds);
    }

    private void buildCallerCsr(IntArray calleeIds, IntArray callerIds) {
        int methodCount = methodNames.size();
        int[] calleeCount = new int[methodCount];
        for (int i = 0; i < callNum; i++) {
            calleeCount[calleeIds.data[i]]++;
        }
        calleeOffset = new int[methodCount + 1];
        for (int i = 0; i < methodCount; i++) {
            calleeOffset[i + 1] = calleeOffset[i] + calleeCount[i];
        }
        int[] position = Arrays.copyOf(calleeOffset, methodCount);
        calleeCallIndices = new int[callNum];
        for (int i = 0; i < callNum; i++) {
            calleeCallIndices[position[calleeIds.data[i]]++] = i;
        }
        callerOfCall = Arrays.copyOf(callerIds.data, callNum);
    }

    private void buildClassCalleeMethodIds(IntArray calleeIds) {
        boolean[] isCallee = new boolean[methodNames.size()];
        for (int i = 0; i < calleeIds.size; i++) {
            isCallee[calleeIds.data[i]] = true;
        }
        Map<String, IntArray> classIdMap = new HashMap<>(1 << 12);
        for (int id = 0; id < isCallee.length; id++) {
            if (!isCallee[id]) {
                continue;
            }
            String fullMethod = methodNames.get(id);
            String className = StringUtils.substringBefore(fullMethod, ":");
            /*
                只索引“不在 class_info 中”的类：缺失类按定义不出现在被解析 jar 的 class_info 中，
                使用点查询只会用到这些类；跳过已解析类可显著减少 map/数组数量与内存。
             */
            if (classJarPathMap.containsKey(className)) {
                continue;
            }
            classIdMap.computeIfAbsent(className, k -> new IntArray(8)).add(id);
        }
        for (Map.Entry<String, IntArray> entry : classIdMap.entrySet()) {
            classCalleeMethodIds.put(entry.getKey(), Arrays.copyOf(entry.getValue().data, entry.getValue().size));
        }
    }

    private static int methodId(Map<String, Integer> methodIdMap, List<String> methodNames, String fullMethod) {
        Integer id = methodIdMap.get(fullMethod);
        if (id != null) {
            return id;
        }
        int newId = methodNames.size();
        methodIdMap.put(fullMethod, newId);
        methodNames.add(fullMethod);
        return newId;
    }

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

    // 可增长的 int 数组
    private static class IntArray {
        private int[] data;
        private int size;

        private IntArray(int capacity) {
            data = new int[Math.max(capacity, 16)];
        }

        private void add(int value) {
            if (size == data.length) {
                data = Arrays.copyOf(data, data.length + (data.length >> 1));
            }
            data[size++] = value;
        }
    }
}