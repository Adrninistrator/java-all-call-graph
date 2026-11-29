package com.adrninistrator.jacg.compatibility;

/**
 * @author adrninistrator
 * @date 2026/9/13
 * @description: jar文件归属枚举（应用jar / lib jar / 未知）
 * 用于决策单元"顶层入口类"身份标注等场景（见 prompt/依赖库兼容性问题分析优化/12 文^ §3）
 * 判定规则：jar完整路径归一化后包含/lib/的为lib jar，其余为应用jar（与 RunnerJarCompatibilityCheck.chooseProjectJarNumSet 一致）
 */
public enum JarKindEnum {

    APP_JAR("应用jar", "jar完整路径不含/lib/（如 apps/project-b.jar），业务方自身代码"),
    LIB_JAR("lib jar", "jar完整路径归一化后包含/lib/，第三方或组织内部组件依赖"),
    UNKNOWN("未知", "类不在当前数据库（如JDK外部类），无法判定"),
    ;

    // 归属名称（输出文件展示用）
    private final String kindName;

    // 判定依据说明
    private final String reason;

    JarKindEnum(String kindName, String reason) {
        this.kindName = kindName;
        this.reason = reason;
    }

    public String getKindName() {
        return kindName;
    }

    public String getReason() {
        return reason;
    }
}
