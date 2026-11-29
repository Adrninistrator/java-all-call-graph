package com.adrninistrator.jacg.compatibility.prefilter;

/**
 * @author adrninistrator
 * @date 2026/10/25
 * @description: 被调用方法跳过判定接口：判定某个被调用方法是否可证明不会产生记录，从而跳过逐方法回查
 */
public interface CalleeMethodSkipDecider extends AutoCloseable {

    /**
     * 指定的被调用方法 hash 是否可跳过
     *
     * @param calleeMethodHash 被调用方法 hash
     * @return true:可跳过 false:需要按原逻辑检查
     */
    boolean isSkippable(String calleeMethodHash);

    @Override
    void close();
}