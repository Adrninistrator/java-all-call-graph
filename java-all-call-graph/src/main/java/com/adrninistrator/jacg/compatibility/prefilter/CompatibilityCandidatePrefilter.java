package com.adrninistrator.jacg.compatibility.prefilter;

import com.adrninistrator.jacg.common.DC;
import com.adrninistrator.jacg.common.enums.DbTableInfoEnum;
import com.adrninistrator.jacg.dboper.DbOperWrapper;
import com.adrninistrator.jacg.util.JACGSqlUtil;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.sql.Connection;
import java.sql.ResultSet;
import java.sql.Statement;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * @author adrninistrator
 * @date 2026/10/25
 * @description: 兼容性检查候选预筛（跳过“可证明不会产生记录”的被调用方法）
 * <p>
 * 原理：CalleeMethodCheckHandler 对每个去重被调用方法 hash 执行类存在性/方法存在性/调用方问题门禁判定，
 * 只有可能产生记录的方法才回查调用点行。因此，满足以下全部条件的方法**一定不会产生任何记录**：
 * 1. 方法在主库+环境库 method_info 中按 (full_method, return_type) 精确存在；
 * 2. 方法为 public；
 * 3. 该方法的所有调用行的 call_type 与方法 static 修饰符一致（不存在 STA 调非静态、或非 STA 调静态的情况）。
 * 这类方法可以直接跳过（check 的 mayHaveCallerIssue() 对它们返回 false，不会读取任何调用点行）。
 * <p>
 * 其余方法（类/方法不存在、非 public、static 不一致、精确 key 查不到但可能经父类解析到）全部保留给原检查处理，
 * 因此不会漏报——这是“跳过可证明安全的方法”，而不是“只检查候选方法”。
 * <p>
 * DYN 行无需特殊处理：其 callee 方法若 public 且 static 一致同样可跳过，否则保留。
 * <p>
 * 验证（project-a 291 jar，2026-10-25）：端到端全部 15 个结果文件与基线整行一致；
 * 但实测检查合计 593s，与未过滤基线（505–563s）持平/略慢，**无实质提速**——耗时大头是非 public 方法的调用行回查，
 * 这些方法必须保留原检查。因此默认关闭，不建议启用（保留为已验证正确的实验实现）。
 */
public class CompatibilityCandidatePrefilter implements CalleeMethodSkipDecider {

    private static final Logger logger = LoggerFactory.getLogger(CompatibilityCandidatePrefilter.class);

    private static final char SEP = '\u0001';
    private static final String CALL_TYPE_INVOKE_STATIC = "STA";
    private static final int FLAG_PUBLIC = 1;
    private static final int FLAG_STATIC = 2;
    private static final long FLAG_MASK = 0xFFFFFFFFFFFFFFFCL;

    private final DbOperWrapper dbOperWrapper;
    private final List<DbOperWrapper> otherDbOperWrapperList;

    // 可跳过的 callee_method_hash（其 hashKey 值）排序数组
    private long[] skippableCalleeMethodHashes = new long[0];

    private long totalRowNum;
    private long unsafeMethodNum;
    private long skippableMethodNum;

    public CompatibilityCandidatePrefilter(DbOperWrapper dbOperWrapper, List<DbOperWrapper> otherDbOperWrapperList) {
        this.dbOperWrapper = dbOperWrapper;
        this.otherDbOperWrapperList = otherDbOperWrapperList == null ? new ArrayList<>() : otherDbOperWrapperList;
    }

    /**
     * 构建“可跳过方法”集合
     *
     * @return true:构建成功 false:构建失败（调用方应回退为全量检查）
     */
    public boolean build() {
        long startTime = System.currentTimeMillis();
        try {
            // 1. 主库+环境库的 method_info：完整方法+返回类型 -> (public, static)
            LongArray methodInfoKeys = new LongArray();
            loadMethodInfo(dbOperWrapper, methodInfoKeys);
            for (DbOperWrapper otherDbOperWrapper : otherDbOperWrapperList) {
                loadMethodInfo(otherDbOperWrapper, methodInfoKeys);
            }
            methodInfoKeys.sort();
            long loadCost = System.currentTimeMillis() - startTime;

            // 2. 扫描 method_call：收集“public 且 static 一致”的方法，其余标记为不可跳过
            LongArray publicConsistentMethods = new LongArray();
            LongArray unsafeMethods = new LongArray();
            String sql = "select " + DC.MC_CALLEE_FULL_METHOD + "," + DC.MC_CALLEE_METHOD_HASH + "," +
                    DC.MC_RAW_RETURN_TYPE + "," + DC.MC_CALL_TYPE +
                    " from " + DbTableInfoEnum.DTIE_METHOD_CALL.getTableName();
            long[] keys = methodInfoKeys.toArray();
            queryAndHandle(dbOperWrapper, sql, rs -> {
                totalRowNum++;
                String calleeFullMethod = rs.getString(1);
                String calleeMethodHash = rs.getString(2);
                String rawReturnType = rs.getString(3);
                String callType = rs.getString(4);
                long methodHash = hashKey(calleeMethodHash);
                long keyHash = hashKey(calleeFullMethod + SEP + rawReturnType);
                long base = keyHash & FLAG_MASK;
                int lo = lowerBound(keys, base);
                int hi = lowerBound(keys, base + 4);
                if (lo == hi) {
                    // 精确 key 不存在（可能方法缺失，或需经父类解析）——不可跳过
                    unsafeMethods.add(methodHash);
                    return;
                }
                boolean callStatic = CALL_TYPE_INVOKE_STATIC.equals(callType);
                for (int i = lo; i < hi; i++) {
                    boolean isPublic = (keys[i] & FLAG_PUBLIC) != 0;
                    boolean isStatic = (keys[i] & FLAG_STATIC) != 0;
                    if (!isPublic || callStatic != isStatic) {
                        unsafeMethods.add(methodHash);
                        return;
                    }
                }
                publicConsistentMethods.add(methodHash);
            });
            long scanCost = System.currentTimeMillis() - startTime - loadCost;

            // 3. 可跳过 = public 且 static 一致 - 不安全
            long[] seenArray = publicConsistentMethods.toArray();
            Arrays.sort(seenArray);
            long[] unsafeArray = unsafeMethods.toArray();
            Arrays.sort(unsafeArray);
            LongArray skippable = new LongArray();
            for (long methodHash : seenArray) {
                if (Arrays.binarySearch(unsafeArray, methodHash) < 0) {
                    skippable.add(methodHash);
                }
            }
            skippableCalleeMethodHashes = skippable.toArray();
            unsafeMethodNum = unsafeArray.length;
            skippableMethodNum = skippableCalleeMethodHashes.length;
            if (skippableMethodNum == 0) {
                logger.warn("候选预筛未找到可跳过的被调用方法，回退为全量检查");
                return false;
            }
            logger.info("候选预筛构建完成 rows={} 可跳过方法={} 不可跳过方法={} load={}ms scan={}ms total={}ms",
                    totalRowNum, skippableMethodNum, unsafeMethodNum, loadCost, scanCost, System.currentTimeMillis() - startTime);
            return true;
        } catch (Exception e) {
            logger.error("候选预筛构建失败，回退为全量检查 ", e);
            return false;
        }
    }

    /**
     * 指定的被调用方法 hash 是否可跳过（可证明不会产生记录）
     */
    public boolean isSkippable(String calleeMethodHash) {
        if (StringUtils.isEmpty(calleeMethodHash)) {
            return false;
        }
        return Arrays.binarySearch(skippableCalleeMethodHashes, hashKey(calleeMethodHash)) >= 0;
    }

    public long getTotalRowNum() {
        return totalRowNum;
    }

    public long getSkippableMethodNum() {
        return skippableMethodNum;
    }

    public long getUnsafeMethodNum() {
        return unsafeMethodNum;
    }

    @Override
    public void close() {
        skippableCalleeMethodHashes = new long[0];
    }

    /**
     * 加载 method_info：key = methodKeyHash(完整方法+返回类型)，低 2 位保存 public/static 标记。
     * 同一 key 可能有多条记录（主库/环境库重复），保留全部，判定时取交集（任一非 public/static 不一致即不可跳过）。
     */
    private void loadMethodInfo(DbOperWrapper dbOperWrapper, LongArray target) throws Exception {
        String sql = "select " + DC.MI_FULL_METHOD + "," + DC.MI_RETURN_TYPE + "," + DC.MI_ACCESS_FLAGS +
                " from " + DbTableInfoEnum.DTIE_METHOD_INFO.getTableName();
        queryAndHandle(dbOperWrapper, sql, rs -> {
            long keyHash = hashKey(rs.getString(1) + SEP + rs.getString(2));
            int accessFlags = rs.getInt(3);
            long flags = 0;
            // ACC_PUBLIC = 0x0001, ACC_STATIC = 0x0008
            if ((accessFlags & 0x0001) != 0) {
                flags |= FLAG_PUBLIC;
            }
            if ((accessFlags & 0x0008) != 0) {
                flags |= FLAG_STATIC;
            }
            target.add((keyHash & FLAG_MASK) | flags);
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

    // 第一个 >= value 的索引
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

    // 可增长的 long 数组（收集哈希后排序二分，避免百万级字符串对象）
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

        private long[] toArray() {
            return Arrays.copyOf(data, size);
        }
    }
}