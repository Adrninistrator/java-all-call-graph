package com.adrninistrator.jacg.compatibility;

import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.lang.management.ManagementFactory;

/**
 * 兼容性检查并行任务的内存门禁（2026-11-14）
 * <p>
 * 并行解析/解压前先检查堆与物理内存；内存不足时调用方应回退串行，避免 OOM 或系统抖动。
 *
 * @author adrninistrator
 * @since 4.1.2.4
 */
public final class ParallelTaskGuard {

    private static final Logger logger = LoggerFactory.getLogger(ParallelTaskGuard.class);

    // 并行任务建议的最小最大堆：2GB
    private static final long MIN_MAX_HEAP = 2L * 1024 * 1024 * 1024;
    // 并行前至少保留 512MB 空闲堆
    private static final long MIN_FREE_HEAP = 512L * 1024 * 1024;
    // 并行前至少保留 1GB 物理内存
    private static final long MIN_FREE_PHYSICAL = 1024L * 1024 * 1024;

    private ParallelTaskGuard() {
    }

    /**
     * 判断是否允许并行执行
     *
     * @param taskName 任务名（仅日志）
     * @return true: 允许并行；false: 调用方回退串行
     */
    public static boolean allowParallel(String taskName) {
        Runtime runtime = Runtime.getRuntime();
        long maxHeap = runtime.maxMemory();
        long usedHeap = runtime.totalMemory() - runtime.freeMemory();
        long freeHeap = maxHeap - usedHeap;
        long freePhysical = getFreePhysicalMemory();

        boolean allow = maxHeap >= MIN_MAX_HEAP && freeHeap >= MIN_FREE_HEAP
                && (freePhysical <= 0 || freePhysical >= MIN_FREE_PHYSICAL);
        if (allow) {
            logger.info("并行任务内存检查通过: {} 最大堆={}MB 空闲堆={}MB 空闲物理内存={}MB", taskName,
                    maxHeap / 1024 / 1024, freeHeap / 1024 / 1024, freePhysical / 1024 / 1024);
        } else {
            logger.warn("并行任务内存不足，回退串行: {} 最大堆={}MB 空闲堆={}MB 空闲物理内存={}MB（要求最大堆>=2GB、空闲堆>=512MB、空闲物理内存>=1GB）",
                    taskName, maxHeap / 1024 / 1024, freeHeap / 1024 / 1024, freePhysical / 1024 / 1024);
        }
        return allow;
    }

    // 空闲物理内存（无法获取时返回 -1，不参与判断）
    private static long getFreePhysicalMemory() {
        try {
            java.lang.management.OperatingSystemMXBean bean = ManagementFactory.getOperatingSystemMXBean();
            if (bean instanceof com.sun.management.OperatingSystemMXBean) {
                return ((com.sun.management.OperatingSystemMXBean) bean).getFreePhysicalMemorySize();
            }
        } catch (Throwable e) {
            logger.debug("获取空闲物理内存失败: {}", e.getMessage());
        }
        return -1L;
    }
}