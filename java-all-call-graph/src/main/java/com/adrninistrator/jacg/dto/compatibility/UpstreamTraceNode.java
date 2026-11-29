package com.adrninistrator.jacg.dto.compatibility;

/**
 * @author adrninistrator
 * @date 2026/8/8
 * @description: 向上追溯命中链中的节点
 */
public class UpstreamTraceNode {

    // 节点唯一类名
    private final String uniqueClassName;

    // 节点完整类名
    private final String className;

    public UpstreamTraceNode(String uniqueClassName, String className) {
        this.uniqueClassName = uniqueClassName;
        this.className = className;
    }

    public String getUniqueClassName() {
        return uniqueClassName;
    }

    public String getClassName() {
        return className;
    }
}
