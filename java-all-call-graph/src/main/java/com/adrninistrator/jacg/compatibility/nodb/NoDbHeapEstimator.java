package com.adrninistrator.jacg.compatibility.nodb;

import java.io.BufferedReader;
import java.io.File;
import java.io.FileInputStream;
import java.io.InputStreamReader;
import java.nio.charset.StandardCharsets;

/**
 * 无主库方法级检查的堆需求估算（检查前预检，避免索引加载 OOM 后静默回退完整主库）
 *
 * <p>估算口径来自 2026-11 实测（见 prompt/mcp/20261103/无主库与完整主库兼容性检查结果差异说明.md）：
 * <ul>
 *   <li>291 jar（103.2 万方法）：纯检查索引堆增量约 1192MB；</li>
 *   <li>391 jar（111.5 万方法）：3GB 堆可完成检查，2GB 预计 OOM；</li>
 *   <li>即每个方法约 1.2KB，且最低可用堆约为索引增量的 1.5–2 倍（含扫描缓冲与结果集合）。</li>
 *   <li>2026-11-10 复核（391 jar / 105.1 万方法，完整无主库检查、不合并查询索引）：
 *       估算需 2307MB；实际堆峰值在 2.5G/3G/4G 堆下分别约 2218/2242/2235MB，
 *       估算偏保守约 3–4%。2.5G 时仅约 4MB 余量，预检跳过属于合理保护。</li>
 * </ul>
 *
 * <p>估算结果用于“快速失败并提示建议 -Xmx”，不是精确值；调用方可只把它作为前置保护，
 * 运行期仍以捕获 {@link OutOfMemoryError} 兜底。
 *
 * @author adrninistrator
 * @since 4.1.2.3
 */
public final class NoDbHeapEstimator {

    // 固定开销（JVM 基础、结果集合、分类器、EL 等）
    private static final long BASE_BYTES = 256L * 1024 * 1024;

    // 每个方法定义在检查索引中的估算占用（实测约 1.2KB/方法，取整并留余量）
    private static final long BYTES_PER_METHOD = 1280L;

    // 安全系数 3/2（最低可用堆约为索引增量的 1.5 倍）
    private static final long SAFETY_MULTIPLIER = 3L;
    private static final long SAFETY_DIVISOR = 2L;

    private NoDbHeapEstimator() {
    }

    /**
     * 估算检查所需的最小堆（含安全系数）
     *
     * @param methodCount 方法定义数（解析产物 method_info.txt 的数据行数）
     * @return 建议的最小堆字节数
     */
    public static long estimateRequiredBytes(long methodCount) {
        if (methodCount <= 0) {
            return BASE_BYTES * SAFETY_MULTIPLIER / SAFETY_DIVISOR;
        }
        return (BASE_BYTES + methodCount * BYTES_PER_METHOD) * SAFETY_MULTIPLIER / SAFETY_DIVISOR;
    }

    /**
     * 统计解析产物 method_info.txt 的数据行数（该文件无表头，一行一个方法定义）
     *
     * @param methodInfoFile 解析产物 method_info.txt
     * @return 数据行数；文件不存在或读取失败返回 -1（表示无法估算，调用方应跳过预检）
     */
    public static long countMethodLines(File methodInfoFile) {
        if (methodInfoFile == null || !methodInfoFile.isFile()) {
            return -1L;
        }
        long count = 0L;
        try (BufferedReader reader = new BufferedReader(
                new InputStreamReader(new FileInputStream(methodInfoFile), StandardCharsets.UTF_8))) {
            while (reader.readLine() != null) {
                count++;
            }
            return count;
        } catch (Exception e) {
            return -1L;
        }
    }

    /**
     * 判断当前堆是否足够执行无主库方法级检查
     *
     * @param maxHeapBytes   当前 JVM 最大堆（Runtime.getRuntime().maxMemory()）
     * @param methodInfoFile 解析产物 method_info.txt
     * @return true=足够或无法估算（不阻塞）；false=预计不足，应快速失败
     */
    public static boolean isHeapSufficient(long maxHeapBytes, File methodInfoFile) {
        long methodCount = countMethodLines(methodInfoFile);
        if (methodCount < 0) {
            // 无解析产物或读取失败：无法估算，不阻塞（运行期由 OOM 捕获兜底）
            return true;
        }
        return maxHeapBytes >= estimateRequiredBytes(methodCount);
    }
}