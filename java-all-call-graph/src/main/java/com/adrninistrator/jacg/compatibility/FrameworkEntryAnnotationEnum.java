package com.adrninistrator.jacg.compatibility;

import org.apache.commons.lang3.StringUtils;

/**
 * @author adrninistrator
 * @date 2026/9/13
 * @description: focused可达性判定的方法级框架入口注解枚举（框架会反射调起的方法上的注解）
 * 用于 FocusedReachabilityAnalyzer 向上BFS的终点分类："框架入口"判定（见 prompt/依赖库兼容性问题分析优化/12 文^ §4.3）
 * 初始化自 CompatibilityCriticalAnnotationEnum 中作用于方法的注解 + Spring MVC 映射补齐
 * 说明：@Component/@Service 等类级注解不入选——框架回调入口在方法上（框架回调的是方法）
 * 二期候选（本枚举不做）：@KafkaListener/@RabbitListener/@JmsListener、CommandLineRunner/ApplicationRunner 按方法名 run 匹配
 */
public enum FrameworkEntryAnnotationEnum {

    // 生命周期（JSR-250 / Jakarta）
    ENTRY_POST_CONSTRUCT("javax.annotation.PostConstruct"),
    ENTRY_POST_CONSTRUCT_J("jakarta.annotation.PostConstruct"),
    ENTRY_PRE_DESTROY("javax.annotation.PreDestroy"),
    ENTRY_PRE_DESTROY_J("jakarta.annotation.PreDestroy"),
    // Spring 框架回调
    ENTRY_EVENT_LISTENER("org.springframework.context.event.EventListener"),
    ENTRY_SCHEDULED("org.springframework.scheduling.annotation.Scheduled"),
    ENTRY_ASYNC("org.springframework.scheduling.annotation.Async"),
    ENTRY_BEAN("org.springframework.context.annotation.Bean"),
    // Spring MVC 映射（框架按请求反射调起）
    ENTRY_REQUEST_MAPPING("org.springframework.web.bind.annotation.RequestMapping"),
    ENTRY_GET_MAPPING("org.springframework.web.bind.annotation.GetMapping"),
    ENTRY_POST_MAPPING("org.springframework.web.bind.annotation.PostMapping"),
    ENTRY_PUT_MAPPING("org.springframework.web.bind.annotation.PutMapping"),
    ENTRY_DELETE_MAPPING("org.springframework.web.bind.annotation.DeleteMapping"),
    ENTRY_PATCH_MAPPING("org.springframework.web.bind.annotation.PatchMapping"),
    // Servlet 3 注解
    ENTRY_WEB_SERVLET("javax.servlet.annotation.WebServlet"),
    ENTRY_WEB_SERVLET_J("jakarta.servlet.annotation.WebServlet"),
    ENTRY_WEB_FILTER("javax.servlet.annotation.WebFilter"),
    ENTRY_WEB_FILTER_J("jakarta.servlet.annotation.WebFilter"),
    ENTRY_WEB_LISTENER("javax.servlet.annotation.WebListener"),
    ENTRY_WEB_LISTENER_J("jakarta.servlet.annotation.WebListener"),
    // JAX-RS
    ENTRY_RS_PATH("javax.ws.rs.Path"),
    ENTRY_RS_PATH_J("jakarta.ws.rs.Path"),
    ENTRY_RS_PROVIDER("javax.ws.rs.ext.Provider"),
    ENTRY_RS_PROVIDER_J("jakarta.ws.rs.ext.Provider"),
    ;

    // 注解完整类名
    private final String annotationName;

    FrameworkEntryAnnotationEnum(String annotationName) {
        this.annotationName = annotationName;
    }

    /**
     * 判断指定注解类名是否命中框架入口注解
     *
     * @param annotationName 注解完整类名
     * @return true: 命中
     */
    public static boolean match(String annotationName) {
        if (StringUtils.isBlank(annotationName)) {
            return false;
        }
        for (FrameworkEntryAnnotationEnum entryAnnotationEnum : values()) {
            if (entryAnnotationEnum.annotationName.equals(annotationName)) {
                return true;
            }
        }
        return false;
    }

    public String getAnnotationName() {
        return annotationName;
    }
}
