package com.adrninistrator.jacg.compatibility;

import org.apache.commons.lang3.StringUtils;

import java.util.List;

/**
 * 组件归属判定（2026-10-24，T7 抽取复用）
 * <p>
 * 规则：
 * - 入口类在应用 jar → 应用代码；
 * - 入口类在 lib jar 且入口类名命中组织内部包前缀 → 组织内部组件；
 * - 入口类在 lib jar 且不命中 → 第三方框架；
 * - 无法判定 jar 归属 → 未知。
 * <p>
 * 包前缀按边界匹配：配置 "cn.example" 等价于 "cn.example."，不会误匹配 "cn.exampleevil"。
 *
 * @author adrninistrator
 * @since 4.1.2.3
 */
public final class ComponentAttributionUtil {

    public static final String COMPONENT_APP = "应用代码";
    public static final String COMPONENT_INTERNAL_ORG = "组织内部组件";
    public static final String COMPONENT_THIRD_PARTY = "第三方框架";
    public static final String COMPONENT_UNKNOWN = "未知";

    private ComponentAttributionUtil() {
    }

    public static String genComponentKind(JarKindEnum jarKindEnum, String entryClass, List<String> organizationPackagePrefixList) {
        if (jarKindEnum == JarKindEnum.APP_JAR) {
            return COMPONENT_APP;
        }
        if (jarKindEnum == JarKindEnum.UNKNOWN) {
            return COMPONENT_UNKNOWN;
        }
        if (organizationPackagePrefixList != null) {
            for (String organizationPackagePrefix : organizationPackagePrefixList) {
                if (isUnderProjectPrefix(entryClass, organizationPackagePrefix)) {
                    return COMPONENT_INTERNAL_ORG;
                }
            }
        }
        return COMPONENT_THIRD_PARTY;
    }

    /**
     * 包前缀边界匹配：避免 "cn.example" 误匹配 "cn.exampleevil"
     */
    public static boolean isUnderProjectPrefix(String className, String prefix) {
        if (StringUtils.isBlank(className) || StringUtils.isBlank(prefix)) {
            return false;
        }
        if (className.equals(prefix)) {
            return true;
        }
        String normalizedPrefix = prefix.endsWith(".") ? prefix : prefix + ".";
        return className.startsWith(normalizedPrefix);
    }
}