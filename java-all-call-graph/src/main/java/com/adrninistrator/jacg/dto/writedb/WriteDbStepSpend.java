package com.adrninistrator.jacg.dto.writedb;

/**
 * @author adrninistrator
 * @date 2026/8/9
 * @description: 写数据库各步骤的耗时信息
 */
public class WriteDbStepSpend {

    // 步骤名称
    private final String stepName;

    // 步骤耗时，单位毫秒
    private final long spendMillis;

    public WriteDbStepSpend(String stepName, long spendMillis) {
        this.stepName = stepName;
        this.spendMillis = spendMillis;
    }

    public String getStepName() {
        return stepName;
    }

    public long getSpendMillis() {
        return spendMillis;
    }
}
