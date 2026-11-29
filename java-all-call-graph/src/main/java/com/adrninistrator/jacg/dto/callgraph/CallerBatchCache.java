package com.adrninistrator.jacg.dto.callgraph;

import com.adrninistrator.jacg.dto.writedb.WriteDbData4MethodCall;

import java.util.List;

/**
 * @author adrninistrator
 * @date 2026/10/9
 * @description: 调用链生成时的方法调用边批量缓存（消除逐行点查的分页末尾空结果查询，见 prompt/提高静态分析速度/生成调用链提速空间评估.md §3.5）
 * <p>
 * 原理：将原来的"每次查一行、末尾必发一次注定为空的查询"改为"一次查一批（默认100行）、批次不满时即知后续为空"。
 * 批次不满（返回行数 < 批次大小）时标记 noMore=true，后续调用直接返回null，不再发起DB查询。
 * <p>
 * 线程安全：每个遍历栈节点持有独立实例，仅在创建该节点的线程内访问（方法级任务并行，节点不跨线程）。
 */
public class CallerBatchCache {

    // 缓存的方法调用边列表（当前批次）
    private List<WriteDbData4MethodCall> batchList;

    // 当前批次消费到的下标
    private int batchIndex = 0;

    // 是否已确认后续无更多数据（上次批次返回不满时置true）
    private boolean noMore = false;

    /**
     * 从缓存中取下一条边（不发起DB查询）
     *
     * @return 下一条边；缓存已耗尽返回null（调用方需决定是否查DB）
     */
    public WriteDbData4MethodCall next() {
        if (batchList == null || batchIndex >= batchList.size()) {
            return null;
        }
        return batchList.get(batchIndex++);
    }

    /**
     * 缓存中是否还有剩余数据
     */
    public boolean hasNext() {
        return batchList != null && batchIndex < batchList.size();
    }

    /**
     * 是否从未发起过DB查询（也未预判过无数据）
     * 用于"方法是否有边"的预判：仅首查前判断，之后不再判断
     */
    public boolean isNeverQueried() {
        return batchList == null && !noMore;
    }

    /**
     * 设置新批次数据（同时判断是否还有后续）
     *
     * @param newBatch    DB查询返回的批次列表
     * @param batchMaxSize 批次大小（用于判断返回不满时标记noMore）
     */
    public void setBatch(List<WriteDbData4MethodCall> newBatch, int batchMaxSize) {
        this.batchList = newBatch;
        this.batchIndex = 0;
        // 返回不满时即知后续无更多数据（空结果查询的确定性消除）
        this.noMore = (newBatch == null || newBatch.size() < batchMaxSize);
    }

    /**
     * 是否已确认后续无更多数据（true时无需再发DB查询确认）
     */
    public boolean isNoMore() {
        return noMore;
    }

    /**
     * 强制标记无更多数据（如遍历被中断、深度超限等场景）
     */
    public void markNoMore() {
        this.noMore = true;
    }

    /**
     * 清空缓存（节点出栈时释放引用，避免内存泄漏）
     */
    public void clear() {
        this.batchList = null;
        this.batchIndex = 0;
        this.noMore = true;
    }
}
