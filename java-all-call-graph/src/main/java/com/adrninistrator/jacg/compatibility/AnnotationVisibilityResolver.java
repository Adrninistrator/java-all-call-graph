package com.adrninistrator.jacg.compatibility;

import com.adrninistrator.javacg2.metadata.JavaCG2AnnotationVisibilityResolver;

/**
 * 缺失注解的保留期/可见性判定（2026-10-23，T8）
 * <p>
 * 字节码解析已下沉到 javacg2（{@link JavaCG2AnnotationVisibilityResolver}），本类保留兼容入口与结果常量。
 *
 * @author adrninistrator
 * @since 1.4.2
 */
public final class AnnotationVisibilityResolver {

    public static final String VISIBILITY_RUNTIME = "RUNTIME";
    public static final String VISIBILITY_CLASS = "CLASS";
    public static final String VISIBILITY_MIXED = "混合";
    public static final String VISIBILITY_UNKNOWN = "未识别";

    private AnnotationVisibilityResolver() {
    }

    /**
     * 判定指定类中注解的可见性
     *
     * @param jarPath             被注解类所在jar路径
     * @param innerPath           被注解类在jar中的内部路径（如 com/foo/Bar.class）
     * @param annotationClassName 缺失注解的完整类名
     * @return RUNTIME / CLASS / null（未找到或读取失败）
     */
    public static String resolve(String jarPath, String innerPath, String annotationClassName) {
        Boolean visible = JavaCG2AnnotationVisibilityResolver.resolveVisible(jarPath, innerPath, annotationClassName);
        if (visible == null) {
            return null;
        }
        return visible ? VISIBILITY_RUNTIME : VISIBILITY_CLASS;
    }
}