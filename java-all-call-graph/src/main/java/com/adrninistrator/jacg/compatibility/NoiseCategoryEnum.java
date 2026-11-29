package com.adrninistrator.jacg.compatibility;

import org.apache.commons.lang3.StringUtils;

import java.util.List;

/**
 * @author adrninistrator
 * @date 2026/8/18
 * @description: 兼容性检查的噪音类别枚举（内置的已知噪音规则，用于决策单元"疑似噪音类别"标记与人工确认清单减量）
 * 数据初始化自 prompt/依赖库兼容性问题分析优化/03 结果收敛方法论的 8 类实战速查表（示例项目 实测校准）
 *
 * 硬约束（在 match 方法中强制，无法通过修改包名清单绕过）：
 * 1. 组织内部包（按 organization_package_prefixes 配置）永不命中噪音——组织内部组件缺失可能是版本错配真实风险；
 * 2. javax.annotation.PostConstruct / javax.annotation.Resource 永不命中噪音——JDK11 移除的 JSR-250 属真实风险（A 级）；
 * 3. javax 与 jakarta 包仅在各类别显式清单内的才命中（如 javax.money.、jakarta.faces.），防止迁移风险被误标噪音。
 */
public enum NoiseCategoryEnum {

    // 编译期注解：CLASS 保留期注解，运行时不加载
    COMPILE_TIME_ANNOTATION("编译期注解", "CLASS 保留期注解，运行时不加载",
            new String[]{"edu.umd.cs.", "org.jetbrains.annotations.", "com.google.auto.", "com.google.errorprone.", "lombok.",
                    "javax.annotation.Nonnull", "javax.annotation.Nullable", "javax.annotation.meta."}),

    // 构建元数据：OSGi/GraalVM 元数据，非对应运行时不生效
    BUILD_METADATA("构建元数据", "OSGi/GraalVM/bnd 元数据，非对应运行时不生效",
            new String[]{"org.osgi.", "aQute.", "com.oracle.svm."}),

    // JVM 语言集成：kotlin/groovy 探测守护，纯 Java 项目不触发
    JVM_LANGUAGE_INTEGRATION("JVM语言集成", "spring/reactor 等对 kotlin/groovy 的探测守护，纯 Java 项目不触发",
            new String[]{"kotlin.", "kotlinx.", "groovy.", "org.codehaus.groovy."}),

    // 备选容器/传输：已选定默认容器/传输实现，备选不装载
    ALTERNATIVE_CONTAINER("备选容器/传输", "已选定默认容器/传输实现（如 Tomcat/netty），备选实现不装载",
            new String[]{"org.eclipse.jetty.", "io.undertow.", "reactor.netty.", "org.conscrypt.", "com.aayushatharva.brotli4j.",
                    "org.apache.tomcat.", "io.netty.incubator.", "org.brotli."}),

    // 框架可选分支：框架对可选特性的存在性探测（ClassUtils.isPresent/条件装配守护）
    FRAMEWORK_OPTIONAL_BRANCH("框架可选分支", "框架对可选集成做存在性探测（ClassUtils.isPresent/@ConditionalOnClass 守护），特性未启用不触发",
            new String[]{"org.crac.", "jakarta.faces.", "jakarta.ejb.", "org.webjars.", "com.rometools.",
                    "jakarta.enterprise.concurrent.", "javax.money.", "com.fasterxml.jackson.dataformat.",
                    // jakarta EE 可选分支（注意：javax.servlet./jakarta.servlet. 本体永不加入——迁移真风险）
                    "jakarta.persistence.", "jakarta.servlet.jsp.", "jakarta.xml.ws.", "jakarta.json.bind.",
                    // POI/excel 可选集成（基础 xlsx 读写不走）
                    "net.sf.saxon.", "org.openxmlformats.schemas.", "com.microsoft.schemas.", "org.tukaani.xz.",
                    "org.apache.batik.", "org.w3c.dom.svg.",
                    // 其他框架可选集成
                    "org.slf4j.ext.", "javax.inject.", "com.oracle.bmc.", "org.apache.log4j.", "org.quartz.",
                    "io.reactivex.", "io.smallrye.", "org.apache.commons.dbcp2.", "org.apache.commons.fileupload.",
                    "net.sf.cglib."}),

    // 数据库多厂商：druid/驱动多 DB 支持，项目只用部分数据库
    MULTI_DB_VENDOR("数据库多厂商", "druid/驱动的多数据库支持，未使用的数据库类型不触发",
            new String[]{"oracle.jdbc.", "org.postgresql.", "com.clickhouse.", "ru.yandex.clickhouse.", "com.github.housepower."}),

    // 可选观测：未启用 tracing/actuator 时不触发
    OPTIONAL_OBSERVABILITY("可选观测", "可选观测集成，未启用 tracing/micrometer/actuator 时不触发",
            new String[]{"io.micrometer.", "org.apache.skywalking.", "io.opentelemetry.", "reactor.blockhound."}),

    // 版本兜底分支：库按 JDK 版本选择实现，新 JDK 走另一分支（sun.misc. 范围过大容易误伤，不内置）
    VERSION_FALLBACK("版本兜底分支", "库作者按 JDK 版本选择实现，新 JDK 走另一分支（如 commons-ssl 的 Java13 类）",
            new String[]{"com.sun.net.ssl."}),
    ;

    // 类别名称
    private final String categoryName;

    // 为什么是噪音（判定依据文本）
    private final String reason;

    // 命中的被引用类（缺失类）包名/类名前缀清单（白名单：仅在清单内才可能命中）
    private final String[] eePackagePrefixes;

    NoiseCategoryEnum(String categoryName, String reason, String[] eePackagePrefixes) {
        this.categoryName = categoryName;
        this.reason = reason;
        this.eePackagePrefixes = eePackagePrefixes;
    }

    /**
     * 判定指定缺失类是否疑似噪音（含硬约束）
     *
     * @param eeClassName              被引用的缺失类完整类名
     * @param organizationPackagePrefixList 组织内部包名前缀列表（组织内部包永不命中噪音）
     * @return 命中的噪音类别；不命中（含命中硬约束）返回 null
     */
    public static NoiseCategoryEnum match(String eeClassName, List<String> organizationPackagePrefixList) {
        // 兼容旧调用：未传入引用位置时按“全注解引用”处理，保持原有行为
        return match(eeClassName, organizationPackagePrefixList, true);
    }

    /**
     * 判定指定缺失类是否疑似噪音（含硬约束）
     *
     * @param eeClassName                  被引用的缺失类完整类名
     * @param organizationPackagePrefixList 组织内部包名前缀列表（组织内部包永不命中噪音）
     * @param allAnnotationReference        单元内引用位置是否全部为注解；false 时“编译期注解”分类不命中
     *                                      （method_body 等方法/字段引用不能按编译期注解降噪，如 lombok.Lombok）
     * @return 命中的噪音类别；不命中（含命中硬约束）返回 null
     */
    public static NoiseCategoryEnum match(String eeClassName, List<String> organizationPackagePrefixList,
                                          boolean allAnnotationReference) {
        if (StringUtils.isBlank(eeClassName)) {
            return null;
        }
        // 硬约束1：组织内部包（组织内部组件）永不命中噪音
        if (organizationPackagePrefixList != null) {
            for (String organizationPackagePrefix : organizationPackagePrefixList) {
                if (ComponentAttributionUtil.isUnderProjectPrefix(eeClassName, organizationPackagePrefix)) {
                    return null;
                }
            }
        }
        // 硬约束2：JDK11 移除的 JSR-250 永不命中噪音（真实 A 级风险）
        if (eeClassName.startsWith("javax.annotation.PostConstruct") || eeClassName.startsWith("javax.annotation.Resource")) {
            return null;
        }
        for (NoiseCategoryEnum noiseCategoryEnum : values()) {
            // 编译期注解仅在“全部引用位置都是 annotation”时命中；
            // method_body/field_type/method_signature/supertype 的方法/字段引用不能按注解降噪
            if (noiseCategoryEnum == COMPILE_TIME_ANNOTATION && !allAnnotationReference) {
                continue;
            }
            for (String prefix : noiseCategoryEnum.eePackagePrefixes) {
                if (eeClassName.startsWith(prefix)) {
                    return noiseCategoryEnum;
                }
            }
        }
        return null;
    }

    public String getCategoryName() {
        return categoryName;
    }

    public String getReason() {
        return reason;
    }

    public String[] getEePackagePrefixes() {
        return eePackagePrefixes;
    }
}
