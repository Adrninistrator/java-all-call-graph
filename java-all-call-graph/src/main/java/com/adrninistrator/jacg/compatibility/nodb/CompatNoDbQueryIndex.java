package com.adrninistrator.jacg.compatibility.nodb;

import com.adrninistrator.jacg.util.JACGClassMethodUtil;
import com.adrninistrator.javacg2.exceptions.JavaCG2RuntimeException;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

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
 * 无主库 MCP 查询索引（内存 CSR）。
 *
 * <p>按现有 MCP 工具口径（唯一类名 + 方法名）回答：
 * query_4callee（谁调用了它）、query_4caller（它调用了谁）、query_method、query_unique_class_name。
 *
 * <p>构建一次 method_call 扫描，支持分页；不依赖完整方法级主库。
 * 调用类型/对象类型/实际返回类型等以字符串字典 + int 引用的方式存储，避免每行字符串开销。
 */
public class CompatNoDbQueryIndex {

    private static final Logger logger = LoggerFactory.getLogger(CompatNoDbQueryIndex.class);

    private final CompatNoDbIndex compatIndex;

    private final Map<String, Integer> methodIdMap = new HashMap<>();
    private final List<String> methodNames = new ArrayList<>();

    // 唯一类名 -> (方法名 -> keyId)，两级映射避免每个调用行拼接字符串键
    private final Map<String, Map<String, Integer>> callerKeyIdMap = new HashMap<>();
    private final Map<String, Map<String, Integer>> calleeKeyIdMap = new HashMap<>();
    private int callerKeyCount;
    private int calleeKeyCount;

    // 方法名 -> 外部库（解析产物 method_info 中不存在）被调用方法信息：完整方法|实际返回类型
    private final Map<String, Set<String>> externalCalleeInfoMap = new HashMap<>();

    // 字符串字典（调用类型/对象类型/实际返回类型/调用方返回类型/被调用方返回类型）
    private final Map<String, Integer> callTypeIdMap = new HashMap<>();
    private final List<String> callTypes = new ArrayList<>();
    private final Map<String, Integer> objTypeIdMap = new HashMap<>();
    private final List<String> objTypes = new ArrayList<>();
    private final Map<String, Integer> actualReturnTypeIdMap = new HashMap<>();
    private final List<String> actualReturnTypes = new ArrayList<>();
    private final Map<String, Integer> callerReturnTypeIdMap = new HashMap<>();
    private final List<String> callerReturnTypes = new ArrayList<>();
    private final Map<String, Integer> calleeReturnTypeIdMap = new HashMap<>();
    private final List<String> calleeReturnTypes = new ArrayList<>();

    // 构建期使用（按解析产物大小预分配，减少扩容拷贝）
    private IntList callerKeyIds;
    private IntList calleeKeyIds;
    private IntList callerMethodIds;
    private IntList calleeMethodIds;
    private IntList callIds;
    private IntList lines;
        private IntList callTypeIds;
    private IntList objTypeIds;
    private IntList actualReturnTypeIds;
    private IntList callerReturnTypeIds;
    private IntList calleeReturnTypeIds;

    private File parserOutputDir;

    // 构建完成后只保留数组
    private int[] callerOffset;
    private int[] callerCallIds;
    private int[] calleeOffset;
    private int[] calleeCallIds;
    private int[] callerMethodIdArray;
    private int[] calleeMethodIdArray;
    // 被调用方法ID -> 调用方方法ID 倒排索引（按偏移 + 调用方ID数组）
    private int[] calleeMethodOffset;
    private int[] calleeMethodCallerIds;
    private int[] callIdArray;
    private int[] lineArray;
        private int[] callTypeIdArray;
    private int[] objTypeIdArray;
    private int[] actualReturnTypeIdArray;
    private int[] callerReturnTypeIdArray;
    private int[] calleeReturnTypeIdArray;
    private int callNum;

    private volatile boolean built = false;
    private volatile boolean externalBuilt = false;
    // 合并扫描模式：构建调用索引时同时记录外部库方法（供 query_method 的 includeNotInJar）
    private boolean recordExternal = false;

    public CompatNoDbQueryIndex(CompatNoDbIndex compatIndex) {
        this.compatIndex = compatIndex;
    }

    /**
     * 构建查询索引（需要先调用 {@link CompatNoDbIndex#load()}）。
     */
    public synchronized void build(File parserOutputDir) throws Exception {
        if (built) {
            return;
        }
        long start = System.currentTimeMillis();
        this.parserOutputDir = parserOutputDir;
        File methodCallFile = new File(parserOutputDir, "method_call.txt");
        beginBuild(estimateCapacity(methodCallFile), false);
        try (Stream<String> stream = Files.lines(methodCallFile.toPath(), StandardCharsets.UTF_8)) {
            stream.forEach(line -> {
                String[] columns = line.split("\t", -1);
                if (columns.length < 9) {
                    return;
                }
                String callerFull = columns[2];
                String calleeWithType = columns[3];
                int typeEnd = calleeWithType.indexOf(')');
                String callType = typeEnd > 1 ? calleeWithType.substring(1, typeEnd) : "";
                String calleeFull = typeEnd >= 0 ? calleeWithType.substring(typeEnd + 1) : calleeWithType;
                String[] callerParsed = parseMethod(callerFull);
                String[] calleeParsed = parseMethod(calleeFull);
                if (callerParsed == null || calleeParsed == null) {
                    return;
                }
                addCall(callerFull, callerParsed, calleeFull, calleeParsed, callType,
                        parseInt(columns[0]), parseInt(columns[4]),
                        columns.length > 7 ? columns[7] : "",
                        columns.length > 9 ? columns[9] : "",
                        columns.length > 5 ? columns[5] : "",
                        // 与写库侧一致：callee_method_hash 使用 method_call.txt 第8列 raw_return_type 原值（不拼接数组维度）
                        columns.length > 8 ? columns[8] : "");
            });
        }
        finishBuild();
        logger.info("兼容性无主库查询索引构建完成，methods={} calls={} 耗时 {}ms",
                methodNames.size(), callNum, System.currentTimeMillis() - start);
    }

    /**
     * 估算索引容量（4,026,788 行 / 约 1.0GB → 约 250 字节/行；略微预留避免扩容）
     */
    public static int estimateCapacity(File methodCallFile) {
        return (int) Math.min(Integer.MAX_VALUE - 8, methodCallFile.length() / 240 + 1024);
    }

    /**
     * 开始增量构建（供检查阶段合并 method_call 单次扫描使用）
     *
     * @param capacity       预估调用行数
     * @param recordExternal 是否同时记录外部库被调用方法（includeNotInJar）
     */
    public synchronized void beginBuild(int capacity, boolean recordExternal) {
        if (built) {
            throw new IllegalStateException("查询索引已构建完成，不能重复开始");
        }
        this.recordExternal = recordExternal;
        callerKeyIds = new IntList(capacity);
        calleeKeyIds = new IntList(capacity);
        callerMethodIds = new IntList(capacity);
        calleeMethodIds = new IntList(capacity);
        callIds = new IntList(capacity);
        lines = new IntList(capacity);
                callTypeIds = new IntList(capacity);
        objTypeIds = new IntList(capacity);
        actualReturnTypeIds = new IntList(capacity);
        callerReturnTypeIds = new IntList(capacity);
        calleeReturnTypeIds = new IntList(capacity);
    }

    /**
     * 增加一条调用记录（在 beginBuild 之后、finishBuild 之前调用）
     * 参数均为 method_call.txt 解析后的字段，返回类型与写库口径一致（调用方 return_type、被调用方 raw_return_type）
     */
    public synchronized void addCall(String callerFullMethod, String calleeFullMethod, String callType,
                                     int callId, int lineNumber,
                                     String calleeObjType, String actualReturnType,
                                     String callerReturnType, String calleeReturnType) {
        addCall(callerFullMethod, parseMethod(callerFullMethod), calleeFullMethod, parseMethod(calleeFullMethod),
                callType, callId, lineNumber, calleeObjType, actualReturnType,
                callerReturnType, calleeReturnType);
    }

    /**
     * 增加一条调用记录（调用方/被调用方已完成解析，避免重复解析）
     */
    public synchronized void addCall(String callerFullMethod, String[] callerParsed,
                                     String calleeFullMethod, String[] calleeParsed,
                                     String callType, int callId, int lineNumber,
                                     String calleeObjType, String actualReturnType,
                                     String callerReturnType, String calleeReturnType) {
        if (built) {
            throw new IllegalStateException("查询索引已构建完成，不能继续添加");
        }
        if (callerKeyIds == null) {
            throw new IllegalStateException("查询索引尚未开始构建，请先调用 beginBuild");
        }
        if (callerParsed == null || calleeParsed == null) {
            return;
        }
        callerMethodIds.add(methodId(callerFullMethod));
        calleeMethodIds.add(methodId(calleeFullMethod));
        callIds.add(callId);
        lines.add(lineNumber);
        callerKeyIds.add(callerKeyId(callerParsed[0], callerParsed[1]));
        calleeKeyIds.add(calleeKeyId(calleeParsed[0], calleeParsed[1]));
        callTypeIds.add(strId(callTypeIdMap, callTypes, nullToEmpty(callType)));
        objTypeIds.add(strId(objTypeIdMap, objTypes, nullToEmpty(calleeObjType)));
        actualReturnTypeIds.add(strId(actualReturnTypeIdMap, actualReturnTypes, nullToEmpty(actualReturnType)));
        callerReturnTypeIds.add(strId(callerReturnTypeIdMap, callerReturnTypes, nullToEmpty(callerReturnType)));
        calleeReturnTypeIds.add(strId(calleeReturnTypeIdMap, calleeReturnTypes, nullToEmpty(calleeReturnType)));
        if (recordExternal) {
            recordExternalMethod(calleeFullMethod, calleeParsed[0], calleeParsed[1], calleeReturnType, actualReturnType);
        }
    }

    /**
     * 结束增量构建：生成 CSR 数组并释放临时结构
     */
    public synchronized void finishBuild() {
        if (built) {
            return;
        }
        if (callerKeyIds == null) {
            throw new IllegalStateException("查询索引尚未开始构建，请先调用 beginBuild");
        }
        callNum = callIds.size();
        callerOffset = buildOffset(callerKeyIds, callerKeyCount);
        calleeOffset = buildOffset(calleeKeyIds, calleeKeyCount);
        callerCallIds = new int[callNum];
        calleeCallIds = new int[callNum];
        int[] callerPos = Arrays.copyOf(callerOffset, callerKeyCount);
        int[] calleePos = Arrays.copyOf(calleeOffset, calleeKeyCount);
        int[] callerKeyArray = callerKeyIds.toArray();
        int[] calleeKeyArray = calleeKeyIds.toArray();
        for (int i = 0; i < callNum; i++) {
            callerCallIds[callerPos[callerKeyArray[i]]++] = i;
            calleeCallIds[calleePos[calleeKeyArray[i]]++] = i;
        }
        callerMethodIdArray = callerMethodIds.toArray();
        calleeMethodIdArray = calleeMethodIds.toArray();
        // 按“被调用方法ID”建立倒排索引：方法级可达性 BFS 需要高频反查调用方，
        // 若线性扫描全部调用行（百万级），单次检查会退化为分钟级；这里一次性构建 O(1) 查询结构
        buildCalleeMethodCallerIndex();
        callIdArray = callIds.toArray();
        lineArray = lines.toArray();
                callTypeIdArray = callTypeIds.toArray();
        objTypeIdArray = objTypeIds.toArray();
        actualReturnTypeIdArray = actualReturnTypeIds.toArray();
        callerReturnTypeIdArray = callerReturnTypeIds.toArray();
        calleeReturnTypeIdArray = calleeReturnTypeIds.toArray();
        // 释放构建期临时列表（查询仅需要数组 + callerKeyIdMap/calleeKeyIdMap + methodNames + methodIdMap）
        // methodIdMap 保留：方法级可达性 BFS 需要按完整方法反查方法 ID
        callerKeyIds = null;
        calleeKeyIds = null;
        callerMethodIds = null;
        calleeMethodIds = null;
        callIds = null;
        lines = null;
                callTypeIds = null;
        objTypeIds = null;
        actualReturnTypeIds = null;
        callerReturnTypeIds = null;
        calleeReturnTypeIds = null;
        built = true;
        if (recordExternal) {
            externalBuilt = true;
        }
    }

    private void recordExternalMethod(String calleeFullMethod, String calleeClassName, String calleeMethodWithArgs,
                                      String rawReturnType, String actualReturnType) {
        if (compatIndex.isParsedMethod(calleeFullMethod, rawReturnType)) {
            return;
        }
        String simpleClassName = calleeClassName.contains(".")
                ? calleeClassName.substring(calleeClassName.lastIndexOf('.') + 1) : calleeClassName;
        String methodHash = "";
        if (rawReturnType != null && !rawReturnType.isEmpty()) {
            String hash = JACGClassMethodUtil.genMethodHashWithLen(calleeFullMethod, rawReturnType);
            methodHash = hash == null ? "" : hash;
        }
        externalCalleeInfoMap
                .computeIfAbsent(simpleClassName + ":" + methodNameOnly(calleeMethodWithArgs), k -> new LinkedHashSet<>())
                .add(calleeFullMethod + "|" + nullToEmpty(actualReturnType) + "|" + methodHash);
    }

    private String nullToEmpty(String value) {
        return value == null ? "" : value;
    }

    public boolean isBuilt() {
        return built;
    }

    /**
     * 查询唯一类名（与 query_unique_class_name 口径一致，不存在返回 null）。
     */
    public String queryUniqueClassName(String className) {
        return compatIndex.queryUniqueClassName(className);
    }

    /**
     * 查询被解析 jar 中的方法信息（完整方法|返回类型）。
     */
    public Set<String> queryParsedMethodInfo(String className, String methodName) {
        return compatIndex.getParsedMethodInfoSet(className, methodName);
    }

    /**
     * 查询不在被解析 jar 中的被调用方法信息（完整方法|返回类型，供 query_method 的 includeNotInJar）。
     * <p>
     * 该信息需要额外扫描一次 method_call，按需构建（避免普通调用关系查询承担额外扫描与内存）。
     */
    public Set<String> queryExternalMethodInfo(String className, String methodName) {
        ensureExternalBuilt();
        String unique = compatIndex.uniqueNameForDb(className);
        String simple = unique.contains(".") ? unique.substring(unique.lastIndexOf('.') + 1) : unique;
        return externalCalleeInfoMap.getOrDefault(simple + ":" + methodName, Collections.emptySet());
    }

    /**
     * 构建外部库被调用方法信息（scan method_call，记录解析产物 method_info 中不存在的方法）
     */
    private synchronized void ensureExternalBuilt() {
        if (externalBuilt) {
            return;
        }
        if (parserOutputDir == null) {
            throw new IllegalStateException("查询索引尚未构建，无法查询 includeNotInJar 方法");
        }
        long start = System.currentTimeMillis();
        File methodCallFile = new File(parserOutputDir, "method_call.txt");
        try (Stream<String> stream = Files.lines(methodCallFile.toPath(), StandardCharsets.UTF_8)) {
            stream.forEach(line -> {
                String[] columns = line.split("\t", -1);
                if (columns.length < 9) {
                    return;
                }
                String calleeWithType = columns[3];
                int typeEnd = calleeWithType.indexOf(')');
                String calleeFull = typeEnd >= 0 ? calleeWithType.substring(typeEnd + 1) : calleeWithType;
                String[] calleeParsed = parseMethod(calleeFull);
                if (calleeParsed == null) {
                    return;
                }
                String rawReturnType = columns.length > 8 ? columns[8] : "";
                if (compatIndex.isParsedMethod(calleeFull, rawReturnType)) {
                    return;
                }
                String simpleClassName = calleeParsed[0].contains(".")
                        ? calleeParsed[0].substring(calleeParsed[0].lastIndexOf('.') + 1) : calleeParsed[0];
                // 编码：完整方法|实际返回类型|方法HASH（HASH 按 raw_return_type 计算，与主库 callee_method_hash 一致）
                String methodHash = "";
                if (!rawReturnType.isEmpty()) {
                    String hash = JACGClassMethodUtil.genMethodHashWithLen(calleeFull, rawReturnType);
                    methodHash = hash == null ? "" : hash;
                }
                externalCalleeInfoMap
                        .computeIfAbsent(simpleClassName + ":" + methodNameOnly(calleeParsed[1]), k -> new LinkedHashSet<>())
                        .add(calleeFull + "|" + (columns.length > 9 ? columns[9] : "") + "|" + methodHash);
            });
        } catch (Exception e) {
            throw new IllegalStateException("构建无主库外部方法信息失败: " + e.getMessage(), e);
        }
        externalBuilt = true;
        logger.info("兼容性无主库外部方法信息构建完成，keys={} 耗时 {}ms",
                externalCalleeInfoMap.size(), System.currentTimeMillis() - start);
    }

    public int countCallers(String className, String methodName) {
        return queryCallIndexes(className, methodName, true).length;
    }

    public int countCallees(String className, String methodName) {
        return queryCallIndexes(className, methodName, false).length;
    }

    public List<CompatCallRecord> queryCallers(String className, String methodName, int offset, int limit) {
        return page(queryCallIndexes(className, methodName, true), offset, limit);
    }

    public List<CompatCallRecord> queryCallees(String className, String methodName, int offset, int limit) {
        return page(queryCallIndexes(className, methodName, false), offset, limit);
    }

    /**
     * 构建“被调用方法ID -> 调用方方法ID”倒排索引（计数排序，O(n)）
     * 方法级可达性 BFS 会高频反查调用方，线性扫描全部调用行不可接受
     */
    private void buildCalleeMethodCallerIndex() {
        int methodNum = methodNames.size();
        int[] offset = new int[methodNum + 1];
        for (int methodId : calleeMethodIdArray) {
            if (methodId >= 0 && methodId < methodNum) {
                offset[methodId + 1]++;
            }
        }
        for (int i = 1; i <= methodNum; i++) {
            offset[i] += offset[i - 1];
        }
        int[] callerIds = new int[callNum];
        int[] pos = Arrays.copyOf(offset, methodNum);
        for (int i = 0; i < callNum; i++) {
            int methodId = calleeMethodIdArray[i];
            if (methodId >= 0 && methodId < methodNum) {
                callerIds[pos[methodId]++] = callerMethodIdArray[i];
            }
        }
        calleeMethodOffset = offset;
        calleeMethodCallerIds = callerIds;
    }

    /**
     * 按被调用方完整方法查询直接调用方完整方法列表（供方法级可达性 BFS 使用）
     *
     * @param calleeFullMethod 被调用方完整方法
     * @return 调用方完整方法列表；无调用方/方法不在索引中返回空列表
     */
    public List<String> queryCallerFullMethodsByCalleeFullMethod(String calleeFullMethod) {
        if (calleeFullMethod == null) {
            return Collections.emptyList();
        }
        Integer calleeMethodId = methodIdMap.get(calleeFullMethod);
        if (calleeMethodId == null || calleeMethodOffset == null
                || calleeMethodId < 0 || calleeMethodId + 1 >= calleeMethodOffset.length) {
            return Collections.emptyList();
        }
        int start = calleeMethodOffset[calleeMethodId];
        int end = calleeMethodOffset[calleeMethodId + 1];
        if (start >= end) {
            return Collections.emptyList();
        }
        List<String> result = new ArrayList<>(end - start);
        for (int i = start; i < end; i++) {
            result.add(methodNames.get(calleeMethodCallerIds[i]));
        }
        return result;
    }

    /**
     * 查询指定方向的调用记录下标（按 call_id 升序，与主库 order by call_id 一致）。
     */
    private int[] queryCallIndexes(String className, String methodName, boolean calleeDirection) {
        checkQueryClassArg(className);
        Map<String, Integer> methodMap = calleeDirection
                ? calleeKeyIdMap.get(compatIndex.uniqueNameForDb(className))
                : callerKeyIdMap.get(compatIndex.uniqueNameForDb(className));
        Integer keyId = methodMap == null ? null : methodMap.get(methodName);
        if (keyId == null) {
            return new int[0];
        }
        int[] offsetArr = calleeDirection ? calleeOffset : callerOffset;
        int[] callIdArr = calleeDirection ? calleeCallIds : callerCallIds;
        int from = offsetArr[keyId];
        int to = offsetArr[keyId + 1];
        int[] result = Arrays.copyOfRange(callIdArr, from, to);
        // 按 call_id 排序；使用装箱排序保持与主库 order by call_id 完全一致的稳定顺序
        Integer[] boxed = new Integer[result.length];
        for (int i = 0; i < result.length; i++) {
            boxed[i] = result[i];
        }
        Arrays.sort(boxed, (a, b) -> Integer.compare(callIdArray[a], callIdArray[b]));
        for (int i = 0; i < result.length; i++) {
            result[i] = boxed[i];
        }
        return result;
    }

    private List<CompatCallRecord> page(int[] callIndexArray, int offset, int limit) {
        List<CompatCallRecord> result = new ArrayList<>();
        int from = Math.min(offset, callIndexArray.length);
        int to = Math.min(from + limit, callIndexArray.length);
        for (int i = from; i < to; i++) {
            int callIndex = callIndexArray[i];
            result.add(new CompatCallRecord(
                    callIdArray[callIndex],
                    methodNames.get(callerMethodIdArray[callIndex]),
                    methodNames.get(calleeMethodIdArray[callIndex]),
                    lineArray[callIndex],
                    callTypes.get(callTypeIdArray[callIndex]),
                    objTypes.get(objTypeIdArray[callIndex]),
                    actualReturnTypes.get(actualReturnTypeIdArray[callIndex]),
                    methodHash(methodNames.get(callerMethodIdArray[callIndex]),
                            callerReturnTypes.get(callerReturnTypeIdArray[callIndex])),
                    methodHash(methodNames.get(calleeMethodIdArray[callIndex]),
                            calleeReturnTypes.get(calleeReturnTypeIdArray[callIndex]))
            ));
        }
        return result;
    }

    private String methodHash(String fullMethod, String returnType) {
        if (returnType == null || returnType.isEmpty()) {
            return "";
        }
        String hash = JACGClassMethodUtil.genMethodHashWithLen(fullMethod, returnType);
        return hash == null ? "" : hash;
    }

    /**
     * 与 MethodCallHandler.checkDuplicateSimpleClassName 一致：简单类名输入存在同名类时报错。
     */
    private void checkQueryClassArg(String className) {
        if (className == null || className.contains(".")) {
            return;
        }
        if (compatIndex.isDuplicateSimpleClassName(className)) {
            throw new JavaCG2RuntimeException("类名 " + className + " 存在同名类，请使用完整类名形式");
        }
    }

    private int methodId(String fullMethod) {
        Integer id = methodIdMap.get(fullMethod);
        if (id != null) {
            return id;
        }
        int newId = methodNames.size();
        methodNames.add(fullMethod);
        methodIdMap.put(fullMethod, newId);
        return newId;
    }

    private int callerKeyId(String className, String methodWithArgs) {
        return keyId(callerKeyIdMap, className, methodWithArgs, true);
    }

    private int calleeKeyId(String className, String methodWithArgs) {
        return keyId(calleeKeyIdMap, className, methodWithArgs, false);
    }

    private int keyId(Map<String, Map<String, Integer>> map, String className, String methodWithArgs, boolean callerDirection) {
        String unique = compatIndex.uniqueNameForDb(className);
        Map<String, Integer> methodMap = map.computeIfAbsent(unique, k -> new HashMap<>());
        String methodName = methodNameOnly(methodWithArgs);
        Integer id = methodMap.get(methodName);
        if (id != null) {
            return id;
        }
        int newId = callerDirection ? callerKeyCount++ : calleeKeyCount++;
        methodMap.put(methodName, newId);
        return newId;
    }

    private int strId(Map<String, Integer> map, List<String> list, String value) {
        Integer id = map.get(value);
        if (id != null) {
            return id;
        }
        int newId = list.size();
        list.add(value);
        map.put(value, newId);
        return newId;
    }

    private int[] buildOffset(IntList keyIds, int keyNum) {
        int[] counts = new int[keyNum];
        int[] array = keyIds.toArray();
        for (int id : array) {
            counts[id]++;
        }
        int[] offset = new int[keyNum + 1];
        for (int i = 0; i < keyNum; i++) {
            offset[i + 1] = offset[i] + counts[i];
        }
        return offset;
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
        return new String[]{base.substring(0, colon), fullMethod.substring(colon + 1)};
    }

    private String methodNameOnly(String methodWithArgs) {
        int paren = methodWithArgs.indexOf('(');
        return paren >= 0 ? methodWithArgs.substring(0, paren) : methodWithArgs;
    }

    private int parseInt(String value) {
        try {
            return Integer.parseInt(value);
        } catch (Exception ignored) {
            return 0;
        }
    }

    /**
     * 单条调用记录。
     */
    public static class CompatCallRecord {
        private final int callId;
        private final String callerFullMethod;
        private final String calleeFullMethod;
        private final int lineNumber;
        private final String callType;
        private final String calleeObjType;
        private final String actualReturnType;
        private final String callerMethodHash;
        private final String calleeMethodHash;

        public CompatCallRecord(int callId, String callerFullMethod, String calleeFullMethod,
                                int lineNumber, String callType,
                                String calleeObjType, String actualReturnType,
                                String callerMethodHash, String calleeMethodHash) {
            this.callId = callId;
            this.callerFullMethod = callerFullMethod;
            this.calleeFullMethod = calleeFullMethod;
            this.lineNumber = lineNumber;
            this.callType = callType;
            this.calleeObjType = calleeObjType;
            this.actualReturnType = actualReturnType;
            this.callerMethodHash = callerMethodHash;
            this.calleeMethodHash = calleeMethodHash;
        }

        public int getCallId() {
            return callId;
        }

        public String getCallerFullMethod() {
            return callerFullMethod;
        }

        public String getCalleeFullMethod() {
            return calleeFullMethod;
        }

        public int getLineNumber() {
            return lineNumber;
        }

        public String getCallType() {
            return callType;
        }

        public String getCalleeObjType() {
            return calleeObjType;
        }

        public String getActualReturnType() {
            return actualReturnType;
        }

        public String getCallerMethodHash() {
            return callerMethodHash;
        }

        public String getCalleeMethodHash() {
            return calleeMethodHash;
        }
    }

    private static class IntList {
        private int[] data;
        private int size;

        IntList() {
            this(1024);
        }

        IntList(int initialCapacity) {
            data = new int[Math.max(initialCapacity, 16)];
        }

        void add(int value) {
            if (size == data.length) {
                data = Arrays.copyOf(data, data.length + (data.length >> 1) + 1);
            }
            data[size++] = value;
        }

        int size() {
            return size;
        }

        int[] toArray() {
            return Arrays.copyOf(data, size);
        }
    }
}