package com.adrninistrator.jacg.compatibility;

/**
 * @author adrninistrator
 * @date 2026/8/8
 * @description: Jar兼容性检查结果的优先级枚举
 */
public enum CompatibilityPriorityEnum {

    P0("P0", "最高优先级-内置高危规则命中（javax到jakarta迁移、JDK11移除模块、JDK内部API封闭、已移除的JDK组件）"),
    P1("P1", "高优先级-框架自动执行相关（Spring/MyBatis等自动实例化或回调的类）"),
    P2("P2", "中优先级-关注范围内（关注范围表达式直接命中）"),
    P2B("P2B", "中优先级-向上追溯到项目类（依赖链非空），无其他命中信号时需人工关注"),
    P3("P3", "低优先级-无任何命中信号且依赖链为空（仅写入全量文件，不进需人工核实文件）"),
    FILTERED("FILTERED", "被过滤-配置了关注范围表达式但未命中且链为空（仅写入全量文件）");

    // 优先级代码
    private final String code;

    // 优先级描述
    private final String description;

    CompatibilityPriorityEnum(String code, String description) {
        this.code = code;
        this.description = description;
    }

    /**
     * 判断该优先级的记录是否需要写入"需人工核实"结果文件
     * P0/P1/P2/P2B（有正向命中信号）需要；P3/FILTERED（无信号）只写入全量文件
     *
     * @return
     */
    public boolean isNeedReview() {
        return this == P0 || this == P1 || this == P2 || this == P2B;
    }

    public String getCode() {
        return code;
    }

    public String getDescription() {
        return description;
    }
}
