package com.adrninistrator.jacg.dto.compatibility;

import java.util.List;

/**
 * @author adrninistrator
 * @date 2026/9/13
 * @description: focused可达性判定中一个"使用点"的判定结果（一个调用缺失类方法的使用点一条，见 prompt/依赖库兼容性问题分析优化/12 文^ §4.4）
 */
public class UsagePointReachability {

    // 终点类型：框架入口
    public static final String END_TYPE_FRAMEWORK = "框架入口";

    // 终点类型：应用入口
    public static final String END_TYPE_APP = "应用入口";

    // 终点类型：零调用方（静态不可达）
    public static final String END_TYPE_NO_CALLER = "零调用方";

    // 终点类型：深度耗尽（不^^）
    public static final String END_TYPE_DEPTH_EXHAUSTED = "深度耗尽";

    // 终点类型：已知影响（关键注解缺失——被注解的自动执行方法不会执行，无需可达性判定）
    public static final String END_TYPE_KNOWN_IMPACT = "已知影响（注解缺失）";

    // 终点类型：入口失效（入口注解类在目标环境缺失，框架不会识别该入口）
    public static final String END_TYPE_ENTRY_INVALID = "入口失效（注解类缺失）";

    // 使用点方法（调用缺失类成员的方法，full_method 形式）
    private final String usageMethod;

    // 缺失类成员（callee_full_method，如 sun.misc.BASE64Encoder:encode(byte[])）
    private final String missingMember;

    // 终点类型（本类的 END_TYPE_* 常量）
    private final String endType;

    // 终点方法 full_method（零调用方时为向上最近断点方法）
    private final String endMethod;

    // 终点依据（注解名 / jar路径 / "全图无调用方" / "深度>上限"）
    private final String endEvidence;

    // 使用点到终点的跳数
    private final int pathDepth;

    // 完整路径（终点在前，使用点在后，full_method 列表）
    private final List<String> path;

    public UsagePointReachability(String usageMethod, String missingMember, String endType, String endMethod,
                                  String endEvidence, int pathDepth, List<String> path) {
        this.usageMethod = usageMethod;
        this.missingMember = missingMember;
        this.endType = endType;
        this.endMethod = endMethod;
        this.endEvidence = endEvidence;
        this.pathDepth = pathDepth;
        this.path = path;
    }

    public String getUsageMethod() {
        return usageMethod;
    }

    public String getMissingMember() {
        return missingMember;
    }

    public String getEndType() {
        return endType;
    }

    public String getEndMethod() {
        return endMethod;
    }

    public String getEndEvidence() {
        return endEvidence;
    }

    public int getPathDepth() {
        return pathDepth;
    }

    public List<String> getPath() {
        return path;
    }

    // 判断该使用点是否可达（框架入口或应用入口）
    public boolean isReachable() {
        return END_TYPE_FRAMEWORK.equals(endType) || END_TYPE_APP.equals(endType);
    }
}
