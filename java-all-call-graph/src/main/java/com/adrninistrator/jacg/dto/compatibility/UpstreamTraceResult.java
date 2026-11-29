package com.adrninistrator.jacg.dto.compatibility;

import java.util.List;

/**
 * @author adrninistrator
 * @date 2026/8/7
 * @description: 类向上追溯结果
 */
public class UpstreamTraceResult {

    // 是否命中（追溯到了项目类）
    private final boolean hit;

    // 最顶层项目类的唯一类名
    private final String topUniqueClassName;

    // 最顶层项目类的完整类名
    private final String topClassName;

    // 命中链（从直接引用方到最顶层项目类，唯一类名以>分隔），未命中时为null
    private final String hitChain;

    // 命中链节点列表（最顶层项目类在前，直接引用方在尾），未命中时为null
    private final List<UpstreamTraceNode> chainNodeList;

    // 追溯深度（直接引用方到最顶层项目类的层级数）
    private final int traceDepth;

    private UpstreamTraceResult(boolean hit, String topUniqueClassName, String topClassName, String hitChain,
                                List<UpstreamTraceNode> chainNodeList, int traceDepth) {
        this.hit = hit;
        this.topUniqueClassName = topUniqueClassName;
        this.topClassName = topClassName;
        this.hitChain = hitChain;
        this.chainNodeList = chainNodeList;
        this.traceDepth = traceDepth;
    }

    public static UpstreamTraceResult genHitResult(String topUniqueClassName, String topClassName, String hitChain,
                                                   List<UpstreamTraceNode> chainNodeList, int traceDepth) {
        return new UpstreamTraceResult(true, topUniqueClassName, topClassName, hitChain, chainNodeList, traceDepth);
    }

    public static UpstreamTraceResult genNotHitResult() {
        return new UpstreamTraceResult(false, null, null, null, null, 0);
    }

    public boolean isHit() {
        return hit;
    }

    public String getTopUniqueClassName() {
        return topUniqueClassName;
    }

    public String getTopClassName() {
        return topClassName;
    }

    public String getHitChain() {
        return hitChain;
    }

    /**
     * 生成完整类名形式的命中链（以最顶层项目类开始，以>分隔），供人工确认
     *
     * @return 未命中时返回null
     */
    public String genHitChainFullClassName() {
        if (chainNodeList == null) {
            return null;
        }
        StringBuilder stringBuilder = new StringBuilder();
        for (UpstreamTraceNode chainNode : chainNodeList) {
            if (stringBuilder.length() > 0) {
                stringBuilder.append(">");
            }
            stringBuilder.append(chainNode.getClassName());
        }
        return stringBuilder.toString();
    }

    public List<UpstreamTraceNode> getChainNodeList() {
        return chainNodeList;
    }

    public int getTraceDepth() {
        return traceDepth;
    }
}
