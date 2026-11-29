package com.adrninistrator.jacg.compatibility;

import org.apache.commons.lang3.StringUtils;

/**
 * @author adrninistrator
 * @date 2026/8/8
 * @description: Jar兼容性检查的内置高危包名规则枚举
 * 命中的（被引用的不存在的类）记录直接定为最高优先级P0，无视关注范围表达式
 */
public enum CompatibilityRiskRuleEnum {

    JAVAX_TO_JAKARTA("javax到jakarta迁移（Jakarta EE 9+全面迁移）",
            new String[]{"javax.servlet.", "javax.persistence.", "javax.validation.", "javax.ws.rs.", "javax.transaction.", "javax.annotation."}),
    JDK11_REMOVED("JDK11起移除的模块（JAXB/JAX-WS/activation/mail等）",
            new String[]{"javax.xml.bind.", "javax.xml.ws.", "javax.jws.", "javax.activation.", "javax.mail."}),
    JDK_INTERNAL("JDK9+模块化后封闭的JDK内部API",
            new String[]{"sun.misc.", "sun.reflect.", "com.sun."}),
    NASHORN_REMOVED("JDK15移除的Nashorn JS引擎",
            new String[]{"jdk.nashorn."}),
    ;

    // 规则描述
    private final String description;

    // 高危包名前缀
    private final String[] packagePrefixes;

    CompatibilityRiskRuleEnum(String description, String[] packagePrefixes) {
        this.description = description;
        this.packagePrefixes = packagePrefixes;
    }

    /**
     * 判断指定的（被引用的不存在的）类名是否命中内置高危包名规则
     *
     * @param className 被引用的不存在的类名
     * @return 命中的规则，未命中返回null
     */
    public static CompatibilityRiskRuleEnum matchRule(String className) {
        if (StringUtils.isBlank(className)) {
            return null;
        }
        for (CompatibilityRiskRuleEnum rule : values()) {
            for (String packagePrefix : rule.packagePrefixes) {
                if (className.startsWith(packagePrefix)) {
                    return rule;
                }
            }
        }
        return null;
    }

    public String getDescription() {
        return description;
    }

    public String[] getPackagePrefixes() {
        return packagePrefixes;
    }
}
