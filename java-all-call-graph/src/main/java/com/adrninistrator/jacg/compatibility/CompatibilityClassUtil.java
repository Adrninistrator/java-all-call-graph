package com.adrninistrator.jacg.compatibility;

import org.apache.commons.lang3.StringUtils;

import java.util.List;

/**
 * 兼容性检查类名分类工具（2026-11-14）
 * <p>
 * 提供与具体项目无关的通用判断：
 * - 是否为 JDK/JDK 模块提供的类；
 * - 是否命中配置的组织内部包前缀。
 * <p>
 * 说明：JDK 类由目标 JDK 环境库判定是否存在；升级前的“旧发布包”不包含 JDK 类，
 * 因此旧包基线比对时必须把 JDK 类标记为“不适用”，不能判为“旧包也无（历史遗留）”。
 *
 * @author adrninistrator
 * @since 4.1.2.2
 */
public final class CompatibilityClassUtil {

    /**
     * JDK/JDK 模块提供的类名前缀
     * <p>
     * javax/jakarta 一并视为不参与旧包基线：javax.* 既包含 JDK 8 提供、JDK 11+ 移除的类
     * （javax.annotation、javax.xml.bind 等），也包含外部 API（javax.servlet）；旧包不能代表其存在性。
     */
    private static final String[] JDK_BASE_PREFIXES = new String[]{
            "java.", "sun.", "com.sun.", "jdk.",
            "org.w3c.", "org.xml.", "org.ietf.", "org.omg."
    };

    /**
     * javax/jakarta 既可能是 JDK 提供，也可能是外部 API；需要结合旧包索引判断
     */
    private static final String[] JAVAX_JAKARTA_PREFIXES = new String[]{
            "javax.", "jakarta."
    };

    private CompatibilityClassUtil() {
    }

    /**
     * 是否为 JDK/JDK 模块提供的类（无旧包索引时的保守判断：javax/jakarta 均视为 JDK 类）
     */
    public static boolean isJdkClass(String className) {
        return startsWithAny(className, JDK_BASE_PREFIXES) || startsWithAny(className, JAVAX_JAKARTA_PREFIXES);
    }

    /**
     * 是否为 JDK/JDK 模块提供的类（结合旧包索引）
     * <p>
     * javax/jakarta：旧包中存在该类 → 外部 API（参与旧包比对）；旧包中不存在 → 视为 JDK/运行时类（基线不适用）。
     * 这样既不会把 javax.annotation 误判为升级删除，也能恢复 javax.servlet → jakarta.servlet 的升级删除标签。
     */
    public static boolean isJdkClass(String className, CompatibilityBaselineIndex oldIndex) {
        if (startsWithAny(className, JDK_BASE_PREFIXES)) {
            return true;
        }
        if (startsWithAny(className, JAVAX_JAKARTA_PREFIXES)) {
            return oldIndex == null || !oldIndex.containsClass(className);
        }
        return false;
    }

    private static boolean startsWithAny(String className, String[] prefixes) {
        if (StringUtils.isBlank(className)) {
            return false;
        }
        for (String prefix : prefixes) {
            if (className.startsWith(prefix)) {
                return true;
            }
        }
        return false;
    }

    /**
     * 是否命中任一前缀（组织内部包等；前缀由配置提供，不在代码中写死具体组织）
     */
    public static boolean startsWithAnyPrefix(String className, List<String> prefixes) {
        if (StringUtils.isBlank(className) || prefixes == null || prefixes.isEmpty()) {
            return false;
        }
        for (String prefix : prefixes) {
            if (StringUtils.isNotBlank(prefix) && className.startsWith(prefix.trim())) {
                return true;
            }
        }
        return false;
    }
}