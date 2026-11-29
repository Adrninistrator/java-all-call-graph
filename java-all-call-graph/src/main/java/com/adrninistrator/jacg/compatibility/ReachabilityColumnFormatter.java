package com.adrninistrator.jacg.compatibility;

import com.adrninistrator.jacg.dto.compatibility.UsagePointReachability;

/**
 * b.2/c.2 可达性路径列格式化（2026-11-16）
 * <p>
 * 无主库与完整主库共用同一格式，避免两处重复维护：
 * 终点类型/终点方法/终点依据/路径深度/路径。
 *
 * @author adrninistrator
 * @date 2026/11/16
 */
public final class ReachabilityColumnFormatter {

    public static final String[] EMPTY_COLUMNS = {"", "", "", "", ""};

    private ReachabilityColumnFormatter() {
    }

    public static String[] format(UsagePointReachability reachability) {
        if (reachability == null) {
            return EMPTY_COLUMNS;
        }
        return new String[]{
                reachability.getEndType(),
                reachability.getEndMethod(),
                reachability.getEndEvidence(),
                String.valueOf(reachability.getPathDepth()),
                reachability.getPath() == null ? "" : String.join(">", reachability.getPath())
        };
    }
}