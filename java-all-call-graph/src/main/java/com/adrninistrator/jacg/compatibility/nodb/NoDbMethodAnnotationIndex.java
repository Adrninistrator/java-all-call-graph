package com.adrninistrator.jacg.compatibility.nodb;

import com.adrninistrator.jacg.compatibility.CompatibilityCriticalAnnotationEnum;
import com.adrninistrator.jacg.compatibility.FrameworkEntryAnnotationEnum;
import org.apache.commons.lang3.StringUtils;

import java.io.BufferedReader;
import java.io.File;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * 无主库方法注解索引（2026-11-16）
 * <p>
 * 统一解析 method_annotation.txt，供 {@link CompatNoDbReachabilityIndex} 与
 * {@link NoDbQueryReachabilityDataProvider} 共用，避免两处重复实现入口/守护/关键注解过滤。
 *
 * @author adrninistrator
 * @date 2026/11/16
 */
public class NoDbMethodAnnotationIndex {

    private static final String FLAG_TAB = "\t";

    // 完整方法 -> 框架入口注解
    private final Map<String, List<String>> methodEntryAnnotationMap = new HashMap<>(1 << 12);
    // 类名 -> 入口注解行（fullMethod\tannotationName；用于同类方法提示，保持原兼容行为）
    private final Map<String, List<String>> classEntryAnnotationMap = new HashMap<>(1 << 14);
    // 完整方法 -> 条件装配守护信息（已拼接简单名）
    private final Map<String, String> methodGuardAnnotationMap = new HashMap<>(1 << 10);
    // 注解 -> 使用该注解的方法（关键注解单元判定用）
    private final Map<String, List<String>> annotationMethodMap = new HashMap<>(1 << 8);

    public NoDbMethodAnnotationIndex(File parserOutputDir) {
        load(new File(parserOutputDir, "method_annotation.txt"));
    }

    private void load(File file) {
        if (!file.isFile()) {
            return;
        }
        try (BufferedReader reader = Files.newBufferedReader(file.toPath(), StandardCharsets.UTF_8)) {
            String line;
            while ((line = reader.readLine()) != null) {
                String[] columns = line.split(FLAG_TAB, -1);
                if (columns.length < 4) {
                    continue;
                }
                String fullMethod = columns[0];
                String annotationName = columns[3];
                if (StringUtils.isBlank(fullMethod) || StringUtils.isBlank(annotationName)) {
                    continue;
                }
                String className = StringUtils.substringBefore(fullMethod, ":");
                if (FrameworkEntryAnnotationEnum.match(annotationName)) {
                    methodEntryAnnotationMap.computeIfAbsent(fullMethod, k -> new ArrayList<>()).add(annotationName);
                    classEntryAnnotationMap.computeIfAbsent(className, k -> new ArrayList<>())
                            .add(fullMethod + FLAG_TAB + annotationName);
                }
                if (isGuardAnnotation(annotationName)) {
                    String guardInfo = StringUtils.substringAfterLast(annotationName, ".");
                    methodGuardAnnotationMap.merge(fullMethod, guardInfo,
                            (oldValue, newValue) -> oldValue + "，" + newValue);
                }
                if (CompatibilityCriticalAnnotationEnum.match(annotationName)) {
                    annotationMethodMap.computeIfAbsent(annotationName, k -> new ArrayList<>()).add(fullMethod);
                }
            }
        } catch (Exception e) {
            // 注解加载失败不阻断检查，仅缺少入口/守护证据
        }
    }

    private boolean isGuardAnnotation(String annotationName) {
        return annotationName.startsWith("org.springframework.boot.autoconfigure.condition.ConditionalOnProperty")
                || annotationName.startsWith("org.springframework.context.annotation.Profile");
    }

    /**
     * 精确查询方法上的框架入口注解
     */
    public List<String> queryEntryAnnotations(String method) {
        List<String> result = methodEntryAnnotationMap.get(method);
        return result == null ? Collections.emptyList() : result;
    }

    /**
     * 兼容旧行为：精确方法注解 + 同类其他方法的入口注解提示
     */
    public List<String> queryEntryAnnotationsIncludingSameClass(String method) {
        List<String> matchedList = new ArrayList<>();
        String className = StringUtils.substringBefore(method, ":");
        List<String> rowList = classEntryAnnotationMap.get(className);
        if (rowList == null || rowList.isEmpty()) {
            return matchedList;
        }
        for (String row : rowList) {
            String rowFullMethod = StringUtils.substringBefore(row, FLAG_TAB);
            String rowAnnotationName = StringUtils.substringAfter(row, FLAG_TAB);
            if (method.equals(rowFullMethod)) {
                if (!matchedList.contains(rowAnnotationName)) {
                    matchedList.add(rowAnnotationName);
                }
            } else if (!matchedList.contains(rowAnnotationName)) {
                matchedList.add(rowAnnotationName + "（同类：" + StringUtils.substringAfter(rowFullMethod, ":") + "）");
            }
        }
        return matchedList;
    }

    /**
     * 精确查询方法上的条件装配守护信息
     */
    public String queryConditionalGuardInfo(String method) {
        return methodGuardAnnotationMap.get(method);
    }

    /**
     * 查询使用指定关键注解的方法（返回 fullMethod\tannotationName）
     */
    public List<String> queryMethodsByAnnotation(Set<String> annotationNameSet) {
        List<String> resultList = new ArrayList<>();
        if (annotationNameSet == null || annotationNameSet.isEmpty()) {
            return resultList;
        }
        for (String annotationName : annotationNameSet) {
            List<String> methodList = annotationMethodMap.get(annotationName);
            if (methodList == null) {
                continue;
            }
            for (String method : methodList) {
                resultList.add(method + FLAG_TAB + annotationName);
            }
        }
        return resultList;
    }
}