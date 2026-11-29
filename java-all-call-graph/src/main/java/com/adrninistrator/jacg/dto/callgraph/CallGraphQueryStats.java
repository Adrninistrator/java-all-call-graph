package com.adrninistrator.jacg.dto.callgraph;

import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicLong;

/**
 * @author adrninistrator
 * @date 2026/10/8
 * @description: 生成调用链过程的查询打点统计（供提速决策的数据依据，见 prompt/提高静态分析速度/生成调用链提速空间评估.md）
 * <p>
 * 统计内容（线程安全，从方法级并行任务线程中记录）：
 * - 任务方法数与任务累计耗时（多线程并行执行，累计值大于墙钟总耗时）
 * - 单行边查询次数（queryOneCallerMethod/queryOneCalleeMethod 每次返回一行，次数即遍历访问的边数，含跨任务重复）
 * - 其中查询返回空的次数（分页末尾的耗尽查询）
 * - 边查询累计耗时及其在任务累计耗时中的占比（DB 查询是否生成阶段的瓶颈）
 * - 行构造次数与累计耗时（genCallerInfo/genCalleeInfo 按行执行，字符串拼接与注解格式化）
 * - 文件写出累计耗时（BufferedWriter.write）与文件创建/关闭累计耗时（genBufferedWriter/closeQuietly/重命名，按任务文件执行）
 * - 去重被展开方法数（每方法平均被单行查询次数 = 边访问重复率——用于评估"按方法取边"类优化的查询节省上限与内存规模）
 * <p>
 * 通过配置参数 call.graph.gen.stats 控制是否开启（默认开启；大项目全量生成时去重方法集合有内存开销，可关闭）
 */
public class CallGraphQueryStats {

    // 是否开启统计（关闭时所有记录方法为空操作）
    private final boolean enabled;

    // 生成任务（方法）数
    private final AtomicLong taskCount = new AtomicLong();

    // 任务累计耗时（纳秒，多线程并行求和）
    private final AtomicLong taskSpendNanos = new AtomicLong();

    // 单行边查询总次数
    private final AtomicLong queryCount = new AtomicLong();

    // 查询返回空行（分页耗尽）的次数
    private final AtomicLong queryNullCount = new AtomicLong();

    // 边查询累计耗时（纳秒）
    private final AtomicLong querySpendNanos = new AtomicLong();

    // 行信息构造累计耗时（纳秒，genCallerInfo/genCalleeInfo：StringBuilder拼接、注解查询等，按行执行）
    private final AtomicLong rowGenSpendNanos = new AtomicLong();

    // 行信息构造执行次数
    private final AtomicLong rowGenCount = new AtomicLong();

    // 文件写出累计耗时（纳秒，BufferedWriter.write）
    private final AtomicLong fileWriteSpendNanos = new AtomicLong();

    // 文件创建/关闭/重命名累计耗时（纳秒，genBufferedWriter/closeQuietly/rename，按任务文件执行）
    private final AtomicLong fileOperSpendNanos = new AtomicLong();

    // 去重被展开的方法hash集合（估算重复率与缓存类优化的内存规模）
    private final Set<String> distinctExpandedMethodHashSet = ConcurrentHashMap.newKeySet();

    public CallGraphQueryStats(boolean enabled) {
        this.enabled = enabled;
    }

    /**
     * 记录一个生成任务（一个方法的完整调用链）执行完毕
     *
     * @param spendNanos 任务耗时（纳秒）
     */
    public void recordTask(long spendNanos) {
        if (!enabled) {
            return;
        }
        taskCount.incrementAndGet();
        taskSpendNanos.addAndGet(spendNanos);
    }

    /**
     * 记录一次单行边查询
     *
     * @param expandedMethodHash 本次查询展开的方法hash（向上链为被调用方法hash，向下链为调用方法hash）
     * @param spendNanos        查询耗时（纳秒）
     * @param resultNull        查询结果是否为空（分页耗尽）
     */
    public void recordQuery(String expandedMethodHash, long spendNanos, boolean resultNull) {
        if (!enabled) {
            return;
        }
        queryCount.incrementAndGet();
        querySpendNanos.addAndGet(spendNanos);
        if (resultNull) {
            queryNullCount.incrementAndGet();
        }
        if (expandedMethodHash != null) {
            distinctExpandedMethodHashSet.add(expandedMethodHash);
        }
    }

    /**
     * 记录一次行信息构造（genCallerInfo/genCalleeInfo，按行执行）
     *
     * @param spendNanos 耗时（纳秒）
     */
    public void recordRowGen(long spendNanos) {
        if (!enabled) {
            return;
        }
        rowGenCount.incrementAndGet();
        rowGenSpendNanos.addAndGet(spendNanos);
    }

    /**
     * 记录一次文件写出（BufferedWriter.write）
     *
     * @param spendNanos 耗时（纳秒）
     */
    public void recordFileWrite(long spendNanos) {
        if (!enabled) {
            return;
        }
        fileWriteSpendNanos.addAndGet(spendNanos);
    }

    /**
     * 记录一次文件创建/关闭/重命名（按任务文件执行）
     *
     * @param spendNanos 耗时（纳秒）
     */
    public void recordFileOper(long spendNanos) {
        if (!enabled) {
            return;
        }
        fileOperSpendNanos.addAndGet(spendNanos);
    }

    /**
     * 生成统计摘要（生成结束后输出）
     *
     * @param totalElapsedMs 生成总耗时（墙钟，毫秒）
     * @return 统计摘要文本
     */
    public String genSummary(long totalElapsedMs) {
        if (!enabled) {
            return "统计未开启";
        }
        // 同时输出到独立统计文件（不受日志配置影响，避免大库全量运行时日志过大导致统计丢失）
        String summaryText = doGenSummary(totalElapsedMs);
        try {
            String statsFilePath = "./build/call_graph_query_stats.txt";
            String line = java.time.LocalDateTime.now() + " " + summaryText + System.lineSeparator();
            java.nio.file.Files.write(java.nio.file.Paths.get(statsFilePath),
                    line.getBytes("UTF-8"),
                    java.nio.file.StandardOpenOption.CREATE, java.nio.file.StandardOpenOption.APPEND);
        } catch (Exception e) {
            // 统计文件写入失败不影响主流程
        }
        return summaryText;
    }

    private String doGenSummary(long totalElapsedMs) {
        if (!enabled) {
            return "统计未开启";
        }
        long taskNum = taskCount.get();
        long queryNum = queryCount.get();
        long queryNullNum = queryNullCount.get();
        long querySpendMs = querySpendNanos.get() / 1000000L;
        long taskSpendMs = taskSpendNanos.get() / 1000000L;
        long rowGenMs = rowGenSpendNanos.get() / 1000000L;
        long rowGenNum = rowGenCount.get();
        long fileWriteMs = fileWriteSpendNanos.get() / 1000000L;
        long fileOperMs = fileOperSpendNanos.get() / 1000000L;
        int distinctMethodNum = distinctExpandedMethodHashSet.size();

        StringBuilder sb = new StringBuilder(384);
        sb.append("生成调用链统计: 任务方法数=").append(taskNum)
                .append(", 生成总耗时=").append(totalElapsedMs).append("ms")
                .append(", 任务累计耗时=").append(taskSpendMs).append("ms（多线程并行求和）")
                .append(", 单行边查询次数=").append(queryNum)
                .append("（其中空结果=").append(queryNullNum).append("）")
                .append(", 边查询累计耗时=").append(querySpendMs).append("ms");
        if (taskSpendMs > 0) {
            sb.append("（占任务累计耗时 ").append(String.format("%.1f", querySpendMs * 100.0 / taskSpendMs)).append("%）");
        }
        sb.append(", 行构造次数=").append(rowGenNum)
                .append(", 行构造耗时=").append(rowGenMs).append("ms");
        if (taskSpendMs > 0) {
            sb.append("（占 ").append(String.format("%.1f", rowGenMs * 100.0 / taskSpendMs)).append("%）");
        }
        sb.append(", 文件写出耗时=").append(fileWriteMs).append("ms")
                .append(", 文件创建关闭耗时=").append(fileOperMs).append("ms");
        if (taskSpendMs > 0) {
            long otherMs = taskSpendMs - querySpendMs - rowGenMs - fileWriteMs - fileOperMs;
            if (otherMs < 0) {
                otherMs = 0;
            }
            sb.append("（两项合计占 ").append(String.format("%.1f", (fileWriteMs + fileOperMs) * 100.0 / taskSpendMs))
                    .append("%，其他（栈/判定/GC等）占 ").append(String.format("%.1f", otherMs * 100.0 / taskSpendMs)).append("%）");
        }
        sb.append(", 去重被展开方法数=").append(distinctMethodNum);
        if (distinctMethodNum > 0) {
            sb.append(", 每方法平均单行查询次数=").append(String.format("%.1f", queryNum * 1.0 / distinctMethodNum))
                    .append("（边访问重复率 ").append(String.format("%.1f", (1 - distinctMethodNum * 1.0 / queryNum) * 100)).append("%）");
        }
        return sb.toString();
    }
}
