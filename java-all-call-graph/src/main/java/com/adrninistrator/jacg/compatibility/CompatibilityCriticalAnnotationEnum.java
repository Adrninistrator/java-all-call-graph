package com.adrninistrator.jacg.compatibility;

import java.util.HashSet;
import java.util.Set;

/**
 * @author adrninistrator
 * @date 2026/8/8
 * @description: Jar兼容性检查的关键注解枚举（框架自动执行相关注解）
 * 被使用的关键注解类不存在时，记录固定定为P1并输出，不受关注范围表达式与追溯结果影响
 * （框架会在启动或运行时自动触发这些注解对应的处理，缺失必然出问题）
 */
public enum CompatibilityCriticalAnnotationEnum {

    // Spring 生命周期/事件/定时/异步
    POST_CONSTRUCT_JAVAX("javax.annotation.PostConstruct"),
    POST_CONSTRUCT_JAKARTA("jakarta.annotation.PostConstruct"),
    PRE_DESTROY_JAVAX("javax.annotation.PreDestroy"),
    PRE_DESTROY_JAKARTA("jakarta.annotation.PreDestroy"),
    RESOURCE_JAVAX("javax.annotation.Resource"),
    RESOURCE_JAKARTA("jakarta.annotation.Resource"),
    EVENT_LISTENER("org.springframework.context.event.EventListener"),
    SCHEDULED("org.springframework.scheduling.annotation.Scheduled"),
    ASYNC("org.springframework.scheduling.annotation.Async"),
    // Spring 组件装配
    COMPONENT("org.springframework.stereotype.Component"),
    SERVICE("org.springframework.stereotype.Service"),
    REPOSITORY("org.springframework.stereotype.Repository"),
    CONTROLLER("org.springframework.stereotype.Controller"),
    REST_CONTROLLER("org.springframework.web.bind.annotation.RestController"),
    CONFIGURATION("org.springframework.context.annotation.Configuration"),
    BEAN("org.springframework.context.annotation.Bean"),
    // JPA/Hibernate
    ENTITY_JAVAX("javax.persistence.Entity"),
    ENTITY_JAKARTA("jakarta.persistence.Entity"),
    TABLE_JAVAX("javax.persistence.Table"),
    TABLE_JAKARTA("jakarta.persistence.Table"),
    MAPPED_SUPERCLASS_JAVAX("javax.persistence.MappedSuperclass"),
    MAPPED_SUPERCLASS_JAKARTA("jakarta.persistence.MappedSuperclass"),
    // MyBatis
    MYBATIS_MAPPER("org.apache.ibatis.annotations.Mapper"),
    MYBATIS_MAPPER_SCAN("org.mybatis.spring.annotation.MapperScan"),
    // Dubbo
    DUBBO_SERVICE("org.apache.dubbo.config.annotation.DubboService"),
    DUBBO_REFERENCE("org.apache.dubbo.config.annotation.DubboReference"),
    // JAX-RS
    JAXRS_PATH_JAVAX("javax.ws.rs.Path"),
    JAXRS_PATH_JAKARTA("jakarta.ws.rs.Path"),
    JAXRS_PROVIDER_JAVAX("javax.ws.rs.ext.Provider"),
    JAXRS_PROVIDER_JAKARTA("jakarta.ws.rs.ext.Provider"),
    // Servlet
    WEB_SERVLET_JAVAX("javax.servlet.annotation.WebServlet"),
    WEB_SERVLET_JAKARTA("jakarta.servlet.annotation.WebServlet"),
    WEB_FILTER_JAVAX("javax.servlet.annotation.WebFilter"),
    WEB_FILTER_JAKARTA("jakarta.servlet.annotation.WebFilter"),
    WEB_LISTENER_JAVAX("javax.servlet.annotation.WebListener"),
    WEB_LISTENER_JAKARTA("jakarta.servlet.annotation.WebListener"),
    // Quartz
    QUARTZ_DISALLOW_CONCURRENT_EXECUTION("org.quartz.DisallowConcurrentExecution"),
    QUARTZ_PERSIST_JOB_DATA_AFTER_EXECUTION("org.quartz.PersistJobDataAfterExecution"),
    ;

    // 注解完整类名
    private final String className;

    // 全部关键注解类名集合（用于O(1)匹配）
    private static final Set<String> ALL_CLASS_NAME_SET = new HashSet<>();

    static {
        for (CompatibilityCriticalAnnotationEnum value : values()) {
            ALL_CLASS_NAME_SET.add(value.className);
        }
    }

    CompatibilityCriticalAnnotationEnum(String className) {
        this.className = className;
    }

    /**
     * 判断指定的（被引用的不存在的）类名是否为关键注解
     *
     * @param className 被引用的不存在的类名
     * @return true: 是关键注解（固定定为P1输出）
     */
    public static boolean match(String className) {
        return className != null && ALL_CLASS_NAME_SET.contains(className);
    }

    public String getClassName() {
        return className;
    }
}
