package com.adrninistrator.jacg.compatibility;

import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.el.enums.ElConfigEnum;
import com.adrninistrator.jacg.el.manager.ElManager;

/**
 * “本次会重新编译的项目类”跳过表达式（2026-11-24）
 * <p>
 * 表达式来源：_jacg_jar_compatibility/skip_compiled_project_scope.av
 * - 未配置：返回 null，不跳过；
 * - 已配置：true=该类的引用发起记录跳过，false=正常检查。
 * <p>
 * 只影响“引用发起方”，不改变项目类范围、不跳过被引用类存在性检查。
 *
 * @author adrninistrator
 * @date 2026/11/24
 */
public class SkipCompiledProjectExpression {

    private final ElManager elManager;

    private SkipCompiledProjectExpression(ElManager elManager) {
        this.elManager = elManager;
    }

    /**
     * 从配置创建；未配置有效表达式（含仅注释）时返回 null
     */
    public static SkipCompiledProjectExpression from(ConfigureWrapper configureWrapper, String outputDirPath) {
        if (configureWrapper == null) {
            return null;
        }
        String expressionText = configureWrapper.getElConfigText(ElConfigEnum.ECE_COMPATIBILITY_SKIP_COMPILED_PROJECT_SCOPE);
        if (!ProjectClassExpression.hasEffectiveExpression(expressionText)) {
            return null;
        }
        return new SkipCompiledProjectExpression(new ElManager(configureWrapper, ElConfigEnum.values(), outputDirPath));
    }

    public boolean isConfigured() {
        return elManager != null;
    }

    /**
     * @return true: 该类的引用发起记录应跳过；false: 正常检查
     */
    public boolean isSkipClass(String jarType, String outerJarPath, String innerJarPath,
                               String classPath, String className) {
        if (elManager == null) {
            return false;
        }
        return Boolean.TRUE.equals(elManager.checkSkipCompiledProjectScope(jarType, outerJarPath,
                innerJarPath, classPath, className));
    }
}