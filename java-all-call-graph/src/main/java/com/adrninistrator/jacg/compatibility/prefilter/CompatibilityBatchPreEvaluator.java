package com.adrninistrator.jacg.compatibility.prefilter;

import com.adrninistrator.jacg.common.DC;
import com.adrninistrator.jacg.common.enums.DbTableInfoEnum;
import com.adrninistrator.jacg.dboper.DbOperWrapper;
import com.adrninistrator.jacg.util.JACGSqlUtil;
import com.adrninistrator.javacg2.common.enums.JavaCG2CallTypeEnum;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.BufferedInputStream;
import java.io.BufferedOutputStream;
import java.io.DataInputStream;
import java.io.DataOutputStream;
import java.io.File;
import java.io.FileInputStream;
import java.io.FileOutputStream;
import java.nio.file.Files;
import java.nio.file.StandardCopyOption;
import java.sql.Connection;
import java.sql.ResultSet;
import java.sql.Statement;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * @author adrninistrator
 * @date 2026/10/25
 * @description: 兼容性检查批量预加载 + 逐行可见性/static 预评估（2026-10-25 原型验证通过）
 * <p>
 * 原理：方法级检查对每个去重被调用方法 hash 逐方法查库判定。把判定所需数据一次性加载到内存：
 * class_info、method_info（含 access_flags）、extends_impl、inner_class，并扫描 method_call 一次，
 * 按 CalleeMethodCheckHandler.checkExistedMethod 的规则逐行预判是否可能产生记录：
 * 1. 被调用类不存在 → 可能产生记录（b.1）；
 * 2. 方法精确签名不存在 → 按父类/接口解析；仍未找到 → 可能产生记录（b.2/b.3）；
 * 3. 方法存在 → 判断 private/protected/default 可见性与 static 一致性，任一调用行不满足 → 可能产生记录。
 * 只有“所有调用行都满足”的方法可跳过（可证明不会产生记录）。
 * <p>
 * 验证（2026-10-25）：
 * - project-a 291 jar：934,008 个去重方法中仅 23,966（2.57%）需要回库，内存约 143MB，
 *   基线 b.1/b.2/b.3 覆盖 missing=0；
 * - 修饰符 fixture（private/protected/default/两种 static 不一致）：5/5 变体记录均被覆盖。
 */
public class CompatibilityBatchPreEvaluator implements CalleeMethodSkipDecider {

    private static final Logger logger = LoggerFactory.getLogger(CompatibilityBatchPreEvaluator.class);

    private static final char SEP = '\u0001';
    private static final String CALL_TYPE_INVOKE_STATIC = "STA";
    private static final String CLASS_NAME_OBJECT = "java.lang.Object";
    private static final String METHOD_NAME_WITH_ARG_TYPE_CLONE = "clone()";

    private static final long FLAG_PUBLIC = 1;
    private static final long FLAG_STATIC = 2;
    private static final long FLAG_PRIVATE = 4;
    private static final long FLAG_PROTECTED = 8;
    private static final long FLAG_MASK = 0xFFFFFFFFFFFFFFF0L;

    // 检查仅处理“存在实际指令”的调用类型，其余 call_type 的行不会产生记录
    private static final Set<String> EXISTS_CALL_TYPES = new HashSet<>(JavaCG2CallTypeEnum.getExistsInstructionList());

    // 预评估结果缓存（DB 旁 sidecar 文件），DB 规模/内容变化时通过指纹失效
    private static final int CACHE_MAGIC = 0x4A434142;
    private static final int CACHE_VERSION = 4;
    private static final String CACHE_FILE_SUFFIX = ".compat_batch_pre_eval";
    private static final long FNV_OFFSET = 0xcbf29ce484222325L;
    private static final long FNV_PRIME = 0x100000001b3L;

    // 方法调用行数低于该值时，批量预评估的构建成本可能超过收益，直接回退全量检查
    private static final long MIN_METHOD_CALL_ROWS = 100_000L;

    private final boolean useCache;

    private final DbOperWrapper dbOperWrapper;
    private final List<DbOperWrapper> otherDbOperWrapperList;

    // 可跳过的被调用方法 hash（hashKey 值）排序数组
    private long[] skippableCalleeMethodHashes = new long[0];

    private long totalRowNum;
    private int distinctMethodNum;
    private int problemMethodNum;

    public CompatibilityBatchPreEvaluator(DbOperWrapper dbOperWrapper, List<DbOperWrapper> otherDbOperWrapperList, boolean useCache) {
        this.dbOperWrapper = dbOperWrapper;
        this.otherDbOperWrapperList = otherDbOperWrapperList == null ? new ArrayList<>() : otherDbOperWrapperList;
        this.useCache = useCache;
    }

    /**
     * 构建“可跳过方法”集合
     *
     * @return true:构建成功 false:构建失败（调用方回退全量检查）
     */
    public boolean build() {
        long startTime = System.currentTimeMillis();
        try {
            // 0. 尝试命中预评估缓存（DB 规模/内容指纹一致时直接复用）
            long fingerprint = computeFingerprint();
            File cacheFile = getCacheFile();
            if (useCache && cacheFile != null && loadCache(cacheFile, fingerprint)) {
                logger.info("批量预评估命中缓存，耗时 {}ms", System.currentTimeMillis() - startTime);
                return true;
            }

            // 小库保护：方法调用行数太少时构建成本可能超过收益，直接回退全量检查
            long methodCallRowNum = queryLong("select count(*) from " + tableName(DbTableInfoEnum.DTIE_METHOD_CALL));
            if (methodCallRowNum < MIN_METHOD_CALL_ROWS) {
                logger.info("方法调用行数 {} 小于批量预评估阈值 {}，跳过批量预评估并回退全量检查",
                        methodCallRowNum, MIN_METHOD_CALL_ROWS);
                return false;
            }
            logger.info("方法调用行数 {}，开始构建批量预评估", methodCallRowNum);

            // 1. 内存元数据
            LongArray classNames = new LongArray();
            loadClassNames(dbOperWrapper, classNames);
            for (DbOperWrapper otherDbOperWrapper : otherDbOperWrapperList) {
                loadClassNames(otherDbOperWrapper, classNames);
            }
            classNames.sort();
            LongArray methodInfoPacked = new LongArray();
            loadMethodInfo(dbOperWrapper, methodInfoPacked);
            for (DbOperWrapper otherDbOperWrapper : otherDbOperWrapperList) {
                loadMethodInfo(otherDbOperWrapper, methodInfoPacked);
            }
            methodInfoPacked.sort();
            long[] methodKeys = methodInfoPacked.toArray();
            Map<String, List<String>> extendsMap = new HashMap<>();
            loadExtends(dbOperWrapper, extendsMap);
            for (DbOperWrapper otherDbOperWrapper : otherDbOperWrapperList) {
                loadExtends(otherDbOperWrapper, extendsMap);
            }
            Map<String, String[]> ancestorCache = new HashMap<>();
            Map<String, String> innerToOuter = new HashMap<>();
            loadInnerClasses(dbOperWrapper, innerToOuter);
            for (DbOperWrapper otherDbOperWrapper : otherDbOperWrapperList) {
                loadInnerClasses(otherDbOperWrapper, innerToOuter);
            }
            Map<String, String[]> outerChainCache = new HashMap<>();
            long loadCost = System.currentTimeMillis() - startTime;

            // 2. 扫描 method_call，逐行预判
            LongArray allHashes = new LongArray();
            LongArray problemHashes = new LongArray();
            long[] counters = new long[7]; // rows, classMissing, methodMissing, visibilityViolation, staticMismatch, safe, resolvedViaAncestor
            long scanStart = System.currentTimeMillis();
            String sql = "select " + DC.MC_CALLEE_FULL_METHOD + "," + DC.MC_CALLEE_METHOD_HASH + "," +
                    DC.MC_RAW_RETURN_TYPE + "," + DC.MC_CALL_TYPE + "," + DC.MC_CALLER_FULL_METHOD +
                    " from " + DbTableInfoEnum.DTIE_METHOD_CALL.getTableName();
            queryAndHandle(dbOperWrapper, sql, rs -> {
                counters[0]++;
                String calleeFullMethod = rs.getString(1);
                String calleeMethodHash = rs.getString(2);
                String rawReturnType = rs.getString(3);
                String callType = rs.getString(4);
                // 先登记方法 hash：非存在指令类型的行不会产生记录，但该方法仍需计入“可跳过”集合
                allHashes.add(hashKey(calleeMethodHash));
                if (!EXISTS_CALL_TYPES.contains(callType)) {
                    counters[5]++;
                    return;
                }
                String callerFullMethod = rs.getString(5);
                int colon = calleeFullMethod.indexOf(':');
                String owner = colon > 0 ? calleeFullMethod.substring(0, colon) : calleeFullMethod;
                int callerColon = callerFullMethod.indexOf(':');
                String callerClass = callerColon > 0 ? callerFullMethod.substring(0, callerColon) : callerFullMethod;
                String nameWithArgs = colon >= 0 ? calleeFullMethod.substring(colon + 1) : calleeFullMethod;

                boolean problem = false;
                if (!classNames.contains(hashKey(owner))) {
                    counters[1]++;
                    problem = true;
                } else {
                    int methodIndex = lookupIndex(methodKeys, hashKey(calleeFullMethod + SEP + rawReturnType));
                    String resolvedClass = methodIndex >= 0 ? owner : null;
                    if (methodIndex < 0) {
                        String[] ancestors = getAncestors(owner, extendsMap, ancestorCache);
                        for (String ancestor : ancestors) {
                            methodIndex = lookupIndex(methodKeys, hashKey(ancestor + ":" + nameWithArgs + SEP + rawReturnType));
                            if (methodIndex >= 0) {
                                resolvedClass = ancestor;
                                counters[6]++;
                                break;
                            }
                        }
                    }
                    if (methodIndex < 0) {
                        counters[2]++;
                        problem = true;
                    } else {
                        long flags = methodKeys[methodIndex];
                        boolean isPublic = (flags & FLAG_PUBLIC) != 0;
                        boolean isStatic = (flags & FLAG_STATIC) != 0;
                        boolean visible;
                        if ((flags & FLAG_PRIVATE) != 0) {
                            visible = callerClass.equals(owner) || checkInnerClassAny(callerClass, owner, innerToOuter, outerChainCache);
                        } else if ((flags & FLAG_PROTECTED) != 0) {
                            visible = callerClass.equals(owner)
                                    || isSubClassOf(owner, callerClass, extendsMap, ancestorCache)
                                    || METHOD_NAME_WITH_ARG_TYPE_CLONE.equals(nameWithArgs)
                                    || samePackage(callerClass, resolvedClass)
                                    || isSubClassOf(resolvedClass, callerClass, extendsMap, ancestorCache);
                        } else if (!isPublic) {
                            visible = callerClass.equals(owner) || samePackage(owner, callerClass);
                        } else {
                            visible = true;
                        }
                        boolean callStatic = CALL_TYPE_INVOKE_STATIC.equals(callType);
                        if (!visible) {
                            counters[3]++;
                            problem = true;
                        }
                        if (callStatic != isStatic) {
                            counters[4]++;
                            problem = true;
                        }
                    }
                }
                if (!problem) {
                    counters[5]++;
                    return;
                }
                problemHashes.add(hashKey(calleeMethodHash));
            });
            long scanCost = System.currentTimeMillis() - scanStart;

            // 3. 可跳过 = 全部去重方法 - 问题方法
            long[] allArray = allHashes.toArray();
            Arrays.sort(allArray);
            int distinctAll = dedupeCount(allArray);
            long[] problemArray = problemHashes.toArray();
            Arrays.sort(problemArray);
            int distinctProblem = dedupeCount(problemArray);
            LongArray skippable = new LongArray();
            long previous = 0;
            boolean first = true;
            for (long methodHash : allArray) {
                if (!first && methodHash == previous) {
                    continue;
                }
                first = false;
                previous = methodHash;
                if (Arrays.binarySearch(problemArray, methodHash) < 0) {
                    skippable.add(methodHash);
                }
            }
            skippableCalleeMethodHashes = skippable.toArray();
            totalRowNum = counters[0];
            distinctMethodNum = distinctAll;
            problemMethodNum = distinctProblem;
            if (skippableCalleeMethodHashes.length == 0) {
                logger.warn("批量预评估未找到可跳过的被调用方法，回退为全量检查");
                return false;
            }
            System.gc();
            Runtime runtime = Runtime.getRuntime();
            long usedMemory = (runtime.totalMemory() - runtime.freeMemory()) / 1024 / 1024;
            logger.info("批量预评估完成 rows={} 去重方法={} 问题方法={} 可跳过方法={} ({}%) load={}ms scan={}ms total={}ms mem={}MB",
                    totalRowNum, distinctMethodNum, problemMethodNum, skippableCalleeMethodHashes.length,
                    String.format("%.2f", skippableCalleeMethodHashes.length * 100.0 / distinctMethodNum),
                    loadCost, scanCost, System.currentTimeMillis() - startTime, usedMemory);
            logger.info("批量预评估计数 classMissingRows={} methodMissingRows={} visibilityViolationRows={} staticMismatchRows={} resolvedViaAncestorRows={}",
                    counters[1], counters[2], counters[3], counters[4], counters[6]);
            if (useCache && cacheFile != null) {
                saveCache(cacheFile, fingerprint);
            }
            return true;
        } catch (Exception e) {
            logger.error("批量预评估构建失败，回退为全量检查 ", e);
            return false;
        }
    }

    @Override
    public boolean isSkippable(String calleeMethodHash) {
        if (StringUtils.isEmpty(calleeMethodHash)) {
            return false;
        }
        return Arrays.binarySearch(skippableCalleeMethodHashes, hashKey(calleeMethodHash)) >= 0;
    }

    public long getTotalRowNum() {
        return totalRowNum;
    }

    public int getDistinctMethodNum() {
        return distinctMethodNum;
    }

    public int getProblemMethodNum() {
        return problemMethodNum;
    }

    @Override
    public void close() {
        skippableCalleeMethodHashes = new long[0];
    }

    private File getCacheFile() {
        try {
            String dbFilePath = dbOperWrapper.getDbOperator().getDbConfInfo().getDbH2FilePath();
            if (StringUtils.isBlank(dbFilePath)) {
                return null;
            }
            return new File(dbFilePath + CACHE_FILE_SUFFIX);
        } catch (Exception e) {
            return null;
        }
    }

    // 指纹：相关表的行数 + max(record_id/call_id) + 缓存版本（行数未变但内容变化时也能失效）
    private long computeFingerprint() {
        long fingerprint = FNV_OFFSET;
        fingerprint = mix(fingerprint, queryLong("select count(*) from " + tableName(DbTableInfoEnum.DTIE_METHOD_CALL)));
        fingerprint = mix(fingerprint, queryLong("select max(" + DC.MC_CALL_ID + ") from " + tableName(DbTableInfoEnum.DTIE_METHOD_CALL)));
        fingerprint = mix(fingerprint, queryLong("select count(*) from " + tableName(DbTableInfoEnum.DTIE_METHOD_INFO)));
        fingerprint = mix(fingerprint, queryLong("select max(record_id) from " + tableName(DbTableInfoEnum.DTIE_METHOD_INFO)));
        fingerprint = mix(fingerprint, queryLong("select count(*) from " + tableName(DbTableInfoEnum.DTIE_CLASS_INFO)));
        fingerprint = mix(fingerprint, queryLong("select max(record_id) from " + tableName(DbTableInfoEnum.DTIE_CLASS_INFO)));
        fingerprint = mix(fingerprint, queryLong("select count(*) from " + tableName(DbTableInfoEnum.DTIE_EXTENDS_IMPL)));
        fingerprint = mix(fingerprint, queryLong("select count(*) from " + tableName(DbTableInfoEnum.DTIE_INNER_CLASS)));
        return mix(fingerprint, CACHE_VERSION);
    }

    private String tableName(DbTableInfoEnum dbTableInfoEnum) {
        return JACGSqlUtil.replaceFlagInSql(dbTableInfoEnum.getTableName(), dbOperWrapper.getDbOperator().getAppName(),
                dbOperWrapper.getDbOperator().getTableSuffix());
    }

    private long queryLong(String sql) {
        Long value = dbOperWrapper.getDbOperator().queryObjectOneColumn(sql, Long.class);
        return value == null ? 0 : value;
    }

    private static long mix(long hash, long value) {
        for (int i = 0; i < 8; i++) {
            hash ^= (value >>> (i * 8)) & 0xFF;
            hash *= FNV_PRIME;
        }
        return hash;
    }

    private boolean loadCache(File cacheFile, long fingerprint) {
        if (!cacheFile.isFile()) {
            return false;
        }
        try (DataInputStream in = new DataInputStream(new BufferedInputStream(new FileInputStream(cacheFile)))) {
            if (in.readInt() != CACHE_MAGIC || in.readInt() != CACHE_VERSION || in.readLong() != fingerprint) {
                logger.info("批量预评估缓存失效，将重新计算 {}", cacheFile.getAbsolutePath());
                return false;
            }
            int count = in.readInt();
            if (count <= 0 || count > 5_000_000) {
                logger.warn("批量预评估缓存数量异常 {}，将重新计算", count);
                return false;
            }
            long[] data = new long[count];
            for (int i = 0; i < count; i++) {
                data[i] = in.readLong();
            }
            Arrays.sort(data);
            skippableCalleeMethodHashes = data;
            logger.info("批量预评估命中缓存 {}，可跳过方法 {}", cacheFile.getAbsolutePath(), count);
            return true;
        } catch (Exception e) {
            logger.warn("读取批量预评估缓存失败，将重新计算 {} ", cacheFile.getAbsolutePath(), e);
            return false;
        }
    }

    private void saveCache(File cacheFile, long fingerprint) {
        File tmpFile = new File(cacheFile.getAbsolutePath() + ".tmp");
        try (DataOutputStream out = new DataOutputStream(new BufferedOutputStream(new FileOutputStream(tmpFile)))) {
            out.writeInt(CACHE_MAGIC);
            out.writeInt(CACHE_VERSION);
            out.writeLong(fingerprint);
            out.writeInt(skippableCalleeMethodHashes.length);
            for (long value : skippableCalleeMethodHashes) {
                out.writeLong(value);
            }
        } catch (Exception e) {
            logger.warn("写入批量预评估缓存失败 {} ", cacheFile.getAbsolutePath(), e);
            tmpFile.delete();
            return;
        }
        try {
            Files.move(tmpFile.toPath(), cacheFile.toPath(), StandardCopyOption.REPLACE_EXISTING);
            logger.info("批量预评估缓存已写入 {}（{} 个方法）", cacheFile.getAbsolutePath(), skippableCalleeMethodHashes.length);
        } catch (Exception e) {
            logger.warn("保存批量预评估缓存失败 {} ", cacheFile.getAbsolutePath(), e);
            tmpFile.delete();
        }
    }

    private void loadClassNames(DbOperWrapper dbOperWrapper, LongArray target) throws Exception {
        String sql = "select " + DC.CI_CLASS_NAME + " from " + DbTableInfoEnum.DTIE_CLASS_INFO.getTableName();
        queryAndHandle(dbOperWrapper, sql, rs -> target.add(hashKey(rs.getString(1))));
    }

    private void loadMethodInfo(DbOperWrapper dbOperWrapper, LongArray target) throws Exception {
        String sql = "select " + DC.MI_FULL_METHOD + "," + DC.MI_RETURN_TYPE + "," + DC.MI_ACCESS_FLAGS +
                " from " + DbTableInfoEnum.DTIE_METHOD_INFO.getTableName();
        queryAndHandle(dbOperWrapper, sql, rs -> {
            long keyHash = hashKey(rs.getString(1) + SEP + rs.getString(2));
            int accessFlags = rs.getInt(3);
            long flags = 0;
            if ((accessFlags & 0x0001) != 0) {
                flags |= FLAG_PUBLIC;
            }
            if ((accessFlags & 0x0008) != 0) {
                flags |= FLAG_STATIC;
            }
            if ((accessFlags & 0x0002) != 0) {
                flags |= FLAG_PRIVATE;
            }
            if ((accessFlags & 0x0004) != 0) {
                flags |= FLAG_PROTECTED;
            }
            target.add((keyHash & FLAG_MASK) | flags);
        });
    }

    private void loadExtends(DbOperWrapper dbOperWrapper, Map<String, List<String>> map) throws Exception {
        String sql = "select " + DC.EI_CLASS_NAME + "," + DC.EI_UPWARD_CLASS_NAME + " from " + DbTableInfoEnum.DTIE_EXTENDS_IMPL.getTableName();
        queryAndHandle(dbOperWrapper, sql, rs -> {
            String className = rs.getString(1);
            String upwardClassName = rs.getString(2);
            if (className != null && upwardClassName != null) {
                map.computeIfAbsent(className, k -> new ArrayList<>()).add(upwardClassName);
            }
        });
    }

    private void loadInnerClasses(DbOperWrapper dbOperWrapper, Map<String, String> innerToOuter) throws Exception {
        String sql = "select " + DC.IC_INNER_CLASS_NAME + "," + DC.IC_OUTER_CLASS_NAME + " from " + DbTableInfoEnum.DTIE_INNER_CLASS.getTableName();
        queryAndHandle(dbOperWrapper, sql, rs -> {
            String inner = rs.getString(1);
            String outer = rs.getString(2);
            if (inner != null && outer != null) {
                innerToOuter.put(inner, outer);
            }
        });
    }

    private void queryAndHandle(DbOperWrapper dbOperWrapper, String sql, RowHandler rowHandler) throws Exception {
        String finalSql = JACGSqlUtil.replaceFlagInSql(sql, dbOperWrapper.getDbOperator().getAppName(),
                dbOperWrapper.getDbOperator().getTableSuffix());
        try (Connection connection = dbOperWrapper.getDbOperator().getConnection();
             Statement statement = connection.createStatement()) {
            statement.setFetchSize(20000);
            try (ResultSet resultSet = statement.executeQuery(finalSql)) {
                while (resultSet.next()) {
                    rowHandler.handle(resultSet);
                }
            }
        }
    }

    private static int lookupIndex(long[] keys, long keyHash) {
        long base = keyHash & FLAG_MASK;
        int lo = lowerBound(keys, base);
        int hi = lowerBound(keys, base + 16);
        return lo == hi ? -1 : lo;
    }

    private static int lowerBound(long[] sorted, long value) {
        int lo = 0;
        int hi = sorted.length;
        while (lo < hi) {
            int mid = (lo + hi) >>> 1;
            if (sorted[mid] < value) {
                lo = mid + 1;
            } else {
                hi = mid;
            }
        }
        return lo;
    }

    private static int dedupeCount(long[] sorted) {
        if (sorted.length == 0) {
            return 0;
        }
        int count = 1;
        for (int i = 1; i < sorted.length; i++) {
            if (sorted[i] != sorted[i - 1]) {
                count++;
            }
        }
        return count;
    }

    private static String[] getAncestors(String owner, Map<String, List<String>> extendsMap, Map<String, String[]> cache) {
        String[] cached = cache.get(owner);
        if (cached != null) {
            return cached;
        }
        LinkedHashSet<String> result = new LinkedHashSet<>();
        ArrayDeque<String> queue = new ArrayDeque<>();
        Set<String> visited = new HashSet<>();
        queue.add(owner);
        while (!queue.isEmpty() && result.size() < 64) {
            String current = queue.poll();
            if (!visited.add(current)) {
                continue;
            }
            List<String> upwardList = extendsMap.get(current);
            if (upwardList == null) {
                continue;
            }
            for (String upward : upwardList) {
                if (StringUtils.isNotBlank(upward) && result.add(upward)) {
                    queue.add(upward);
                }
            }
        }
        result.add(CLASS_NAME_OBJECT);
        String[] ancestors = result.toArray(new String[0]);
        cache.put(owner, ancestors);
        return ancestors;
    }

    private static String[] getOuterChain(String className, Map<String, String> innerToOuter, Map<String, String[]> cache) {
        String[] cached = cache.get(className);
        if (cached != null) {
            return cached;
        }
        LinkedHashSet<String> outers = new LinkedHashSet<>();
        String current = className;
        while (true) {
            String outer = innerToOuter.get(current);
            if (outer == null || outer.isEmpty() || !outers.add(outer)) {
                break;
            }
            current = outer;
        }
        String[] result = outers.toArray(new String[0]);
        cache.put(className, result);
        return result;
    }

    private static boolean checkInnerClassAny(String className1, String className2,
                                              Map<String, String> innerToOuter, Map<String, String[]> cache) {
        String[] outer1 = getOuterChain(className1, innerToOuter, cache);
        String[] outer2 = getOuterChain(className2, innerToOuter, cache);
        for (String outer : outer2) {
            if (outer.equals(className1)) {
                return true;
            }
        }
        for (String outer : outer1) {
            if (outer.equals(className2)) {
                return true;
            }
        }
        for (String outer : outer1) {
            for (String other : outer2) {
                if (outer.equals(other)) {
                    return true;
                }
            }
        }
        return false;
    }

    private static boolean samePackage(String className1, String className2) {
        return getPackageName(className1).equals(getPackageName(className2));
    }

    private static String getPackageName(String className) {
        int index = className.lastIndexOf('.');
        return index < 0 ? "" : className.substring(0, index);
    }

    private static boolean isSubClassOf(String upwardClassName, String downwardClassName,
                                        Map<String, List<String>> extendsMap, Map<String, String[]> ancestorCache) {
        for (String ancestor : getAncestors(downwardClassName, extendsMap, ancestorCache)) {
            if (ancestor.equals(upwardClassName)) {
                return true;
            }
        }
        return false;
    }

    private static long hashKey(String value) {
        long hash = 0xcbf29ce484222325L;
        for (int i = 0; i < value.length(); i++) {
            hash ^= value.charAt(i);
            hash *= 0x100000001b3L;
        }
        return hash;
    }

    @FunctionalInterface
    private interface RowHandler {
        void handle(ResultSet resultSet) throws Exception;
    }

    private static final class LongArray {
        private long[] data = new long[1 << 16];
        private int size;

        private void add(long value) {
            if (size == data.length) {
                data = Arrays.copyOf(data, data.length << 1);
            }
            data[size++] = value;
        }

        private void sort() {
            Arrays.sort(data, 0, size);
        }

        private boolean contains(long value) {
            return Arrays.binarySearch(data, 0, size, value) >= 0;
        }

        private long[] toArray() {
            return Arrays.copyOf(data, size);
        }
    }
}