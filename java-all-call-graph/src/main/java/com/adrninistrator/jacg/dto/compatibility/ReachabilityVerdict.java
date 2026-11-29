package com.adrninistrator.jacg.dto.compatibility;

import java.util.List;

/**
 * @author adrninistrator
 * @date 2026/9/13
 * @description: focused可达性判定的单元结论（见 prompt/依赖库兼容性问题分析优化/12 文^ §4.2/§4.4）
 */
public class ReachabilityVerdict {

    // 单元结论：可达（框架入口触发）
    public static final String VERDICT_REACHABLE_FRAMEWORK = "REACHABLE_FRAMEWORK";

    // 单元结论：可达（应用代码路径）
    public static final String VERDICT_REACHABLE_APP = "REACHABLE_APP";

    // 单元结论：静态不可达（使用点挂靠方法零调用方）
    public static final String VERDICT_STATIC_UNREACHABLE = "STATIC_UNREACHABLE";

    // 单元结论：静态证据不足（深度耗尽/使用点未查到）
    public static final String VERDICT_INCONCLUSIVE = "INCONCLUSIVE";

    // 单元结论：关键注解缺失（已知影响）——注解类不存在时框架无法识别注解，被注解的自动执行方法不会执行
    public static final String VERDICT_KNOWN_IMPACT = "KNOWN_IMPACT";

    // 单元结论：入口失效（入口注解类在目标环境缺失）
    public static final String VERDICT_ENTRY_INVALID = "ENTRY_INVALID";

    // 决策单元key（优先级|顶层入口类|缺失根包）
    private final String unitKey;

    // 单元结论（本类的 VERDICT_* 常量）
    private final String verdict;

    // 中文结论话术（报告直用）
    private final String verdictText;

    // 全部使用点的判定结果
    private final List<UsagePointReachability> usagePointList;

    // 判定耗时（毫秒）
    private final long spendMs;

    public ReachabilityVerdict(String unitKey, String verdict, String verdictText,
                               List<UsagePointReachability> usagePointList, long spendMs) {
        this.unitKey = unitKey;
        this.verdict = verdict;
        this.verdictText = verdictText;
        this.usagePointList = usagePointList;
        this.spendMs = spendMs;
    }

    public String getUnitKey() {
        return unitKey;
    }

    public String getVerdict() {
        return verdict;
    }

    public String getVerdictText() {
        return verdictText;
    }

    public List<UsagePointReachability> getUsagePointList() {
        return usagePointList;
    }

    public long getSpendMs() {
        return spendMs;
    }

    /**
     * 聚合多个使用点结论（框架入口 > 应用入口 > 深度耗尽 > 零调用方）
     * focused 报告与 query_call_chain 必须使用同一口径，避免同一方法得出不同结论
     *
     * @param usagePointList 使用点判定结果
     * @return 单元结论（本类 VERDICT_* 常量）
     */
    public static String aggregateVerdict(List<UsagePointReachability> usagePointList) {
        boolean anyFramework = false;
        boolean anyApp = false;
        boolean anyNoCaller = false;
        boolean anyDepthExhausted = false;
        boolean anyKnownImpact = false;
        boolean anyEntryInvalid = false;
        if (usagePointList != null) {
            for (UsagePointReachability usagePoint : usagePointList) {
                if (usagePoint == null || usagePoint.getEndType() == null) {
                    anyDepthExhausted = true;
                    continue;
                }
                switch (usagePoint.getEndType()) {
                    case UsagePointReachability.END_TYPE_FRAMEWORK:
                        anyFramework = true;
                        break;
                    case UsagePointReachability.END_TYPE_APP:
                        anyApp = true;
                        break;
                    case UsagePointReachability.END_TYPE_NO_CALLER:
                        anyNoCaller = true;
                        break;
                    case UsagePointReachability.END_TYPE_KNOWN_IMPACT:
                        anyKnownImpact = true;
                        break;
                    case UsagePointReachability.END_TYPE_ENTRY_INVALID:
                        anyEntryInvalid = true;
                        break;
                    default:
                        anyDepthExhausted = true;
                        break;
                }
            }
        }
        if (anyFramework) {
            return VERDICT_REACHABLE_FRAMEWORK;
        }
        if (anyApp) {
            return VERDICT_REACHABLE_APP;
        }
        if (anyKnownImpact) {
            return VERDICT_KNOWN_IMPACT;
        }
        if (anyEntryInvalid) {
            return VERDICT_ENTRY_INVALID;
        }
        if (anyDepthExhausted) {
            return VERDICT_INCONCLUSIVE;
        }
        if (anyNoCaller) {
            return VERDICT_STATIC_UNREACHABLE;
        }
        return VERDICT_INCONCLUSIVE;
    }

    // 生成结论话术（固定话术，与报告输出一致）
    public static String genVerdictText(String verdict) {
        switch (verdict) {
            case VERDICT_REACHABLE_FRAMEWORK:
                return "可达（框架入口触发）——使用点会被框架实际调起，建议定级A重点确认";
            case VERDICT_REACHABLE_APP:
                return "可达（应用代码路径）——应用自身调用到使用点，建议定级A/B按影响面确认";
            case VERDICT_STATIC_UNREACHABLE:
                return "静态不可达（使用点挂靠方法零调用方）——死代码或仅反射/SPI可达，建议定级C(needs-runtime-check)或降级";
            case VERDICT_KNOWN_IMPACT:
                return "关键注解缺失（已知影响）——注解类不存在时框架无法识别注解，被注解的自动执行方法不会被执行"
                        + "（如@PostConstruct/@PreDestroy生命周期回调不调用、@Resource注入不发生），无需可达性判定，建议定级A重点确认";
            case VERDICT_ENTRY_INVALID:
                return "入口失效（注解类缺失）——入口注解类在目标环境不存在，框架不会识别该入口，不能按“框架入口可达”判定，建议定级A重点确认";
            default:
                return "静态证据不足（深度耗尽/使用点未查到）——需人工逐跳或补jar重跑";
        }
    }
}
