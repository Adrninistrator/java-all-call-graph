package com.adrninistrator.jacg.compatibility;

import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.el.enums.ElConfigEnum;
import com.adrninistrator.jacg.el.manager.ElManager;
import org.apache.commons.lang3.StringUtils;

/**
 * 项目类范围表达式（2026-11-08）
 * <p>
 * 表达式来源：_jacg_jar_compatibility/project_class_scope.av
 * - 未配置：返回 null，调用方使用内置结构识别；
 * - 已配置：true=项目类，false=依赖类。
 *
 * @author adrninistrator
 * @date 2026/11/8
 */
public class ProjectClassExpression {

    private final ElManager elManager;

    public ProjectClassExpression(ElManager elManager) {
        this.elManager = elManager;
    }

    /**
     * 从配置创建；未配置有效表达式（含仅注释）时返回 null
     */
    public static ProjectClassExpression from(ConfigureWrapper configureWrapper, String outputDirPath) {
        if (!hasEffectiveProjectClassScope(configureWrapper)) {
            return null;
        }
        return new ProjectClassExpression(new ElManager(configureWrapper, ElConfigEnum.values(), outputDirPath));
    }

    /**
     * 使用已有的 ElManager 创建；未配置有效表达式（含仅注释）时返回 null
     */
    public static ProjectClassExpression from(ElManager elManager, ConfigureWrapper configureWrapper) {
        if (elManager == null || !hasEffectiveProjectClassScope(configureWrapper)) {
            return null;
        }
        return new ProjectClassExpression(elManager);
    }

    /**
     * 判断是否配置了有效的项目类范围表达式（唯一判断入口）
     */
    private static boolean hasEffectiveProjectClassScope(ConfigureWrapper configureWrapper) {
        if (configureWrapper == null) {
            return false;
        }
        String expressionText = configureWrapper.getElConfigText(ElConfigEnum.ECE_COMPATIBILITY_PROJECT_CLASS_SCOPE);
        return hasEffectiveExpression(expressionText);
    }

    public boolean isConfigured() {
        return elManager != null;
    }

    /**
     * @return null: 未配置；true: 项目类；false: 依赖类
     */
    public Boolean isProjectClass(String jarType, String outerJarPath, String innerJarPath,
                                  String classPath, String className) {
        if (elManager == null) {
            return null;
        }
        return elManager.checkProjectClassScope(jarType, outerJarPath, innerJarPath, classPath, className);
    }

    /**
     * 判断表达式文本中是否有有效内容（忽略空行与 # / // 注释行）
     */
    public static boolean hasEffectiveExpression(String expressionText) {
        if (StringUtils.isBlank(expressionText)) {
            return false;
        }
        for (String line : expressionText.split("\\r?\\n")) {
            String trimmed = line.trim();
            if (trimmed.isEmpty() || trimmed.startsWith("#") || trimmed.startsWith("//")) {
                continue;
            }
            return true;
        }
        return false;
    }
}
