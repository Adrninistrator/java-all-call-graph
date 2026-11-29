package com.adrninistrator.jacg.compatibility;

import com.adrninistrator.jacg.el.manager.ElManager;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.EnumMap;
import java.util.Map;

/**
 * @author adrninistrator
 * @date 2026/8/8
 * @description: Jar兼容性检查记录分类器，对每条"被引用但不存在"的记录判定优先级
 * 判定顺序：
 * 1. P1：被引用的不存在类是关键注解（框架自动执行相关），固定输出
 * 2. P0：被引用的缺失类命中内置高危包名规则（无视关注范围表达式）
 * 3. 未配置关注范围表达式时，其余记录为P3
 * 4. 配置了关注范围表达式时，引用方/被引用方任一命中即纳入P2；未命中但链非空（追溯到项目类）为P2B，否则过滤
 */
public class CompatibilityRecordClassifier {
    private static final Logger logger = LoggerFactory.getLogger(CompatibilityRecordClassifier.class);

    private final ElManager elManager;

    // 是否配置了关注范围表达式
    private final boolean focusExpressionExists;

    // 各优先级的记录数统计
    private final Map<CompatibilityPriorityEnum, Integer> priorityCountMap = new EnumMap<>(CompatibilityPriorityEnum.class);

    public CompatibilityRecordClassifier(ElManager elManager) {
        this.elManager = elManager;
        this.focusExpressionExists = elManager != null && elManager.checkExistsJCCFocusExpression();
    }

    /**
     * 对一条"被引用但不存在"的记录判定优先级
     *
     * @param erClassName      引用方完整类名
     * @param eeClassName      被引用方（不存在的）完整类名
     * @param tracedToProject  引用方是否可向上追溯到项目类（依赖链非空）
     * @return 优先级
     */
    public CompatibilityPriorityEnum classify(String erClassName, String eeClassName, boolean tracedToProject) {
        CompatibilityPriorityEnum priority = doClassify(erClassName, eeClassName, tracedToProject);
        priorityCountMap.merge(priority, 1, Integer::sum);
        return priority;
    }

    private CompatibilityPriorityEnum doClassify(String erClassName, String eeClassName, boolean tracedToProject) {
        // P1：被使用的关键注解（框架自动执行相关）不存在，固定输出（更具体的规则优先于P0的包名规则）
        if (CompatibilityCriticalAnnotationEnum.match(eeClassName)) {
            if (logger.isDebugEnabled()) {
                logger.debug("命中关键注解 {} {}", erClassName, eeClassName);
            }
            return CompatibilityPriorityEnum.P1;
        }

        // P0：内置高危规则（被引用的缺失类特征），无视关注范围
        CompatibilityRiskRuleEnum riskRule = CompatibilityRiskRuleEnum.matchRule(eeClassName);
        if (riskRule != null) {
            if (logger.isDebugEnabled()) {
                logger.debug("命中内置高危规则 {} {} {}", riskRule, erClassName, eeClassName);
            }
            return CompatibilityPriorityEnum.P0;
        }

        if (!focusExpressionExists) {
            /*
                未配置关注范围表达式：链非空（追溯到项目类）定为P2B需人工关注，
                链为空的为P3（无命中信号，只写全量文件不进需人工核实文件）
             */
            return tracedToProject ? CompatibilityPriorityEnum.P2B : CompatibilityPriorityEnum.P3;
        }

        if (elManager.checkFocusJCCClassReference(erClassName, eeClassName)) {
            // 关注范围表达式：引用方/被引用方任一命中即纳入P2
            return CompatibilityPriorityEnum.P2;
        }

        /*
            未命中关注范围表达式，但引用方可向上追溯到项目类（依赖链非空）时定为P2B（追溯命中），否则过滤
            （避免关注范围表达式把"依赖链能传导到项目的库内部类引用"误过滤）
         */
        return tracedToProject ? CompatibilityPriorityEnum.P2B : CompatibilityPriorityEnum.FILTERED;
    }

    /**
     * 生成各优先级记录数的统计信息
     *
     * @return
     */
    public String genCountSummary() {
        StringBuilder stringBuilder = new StringBuilder();
        for (CompatibilityPriorityEnum priority : CompatibilityPriorityEnum.values()) {
            stringBuilder.append(priority.getCode()).append(":").append(priorityCountMap.getOrDefault(priority, 0)).append(" ");
        }
        return stringBuilder.toString();
    }

    /**
     * 是否配置了关注范围表达式
     *
     * @return
     */
    public boolean isFocusExpressionExists() {
        return focusExpressionExists;
    }
}
