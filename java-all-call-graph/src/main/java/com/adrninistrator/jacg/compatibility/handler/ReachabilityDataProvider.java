package com.adrninistrator.jacg.compatibility.handler;

import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * 可达性判定的数据源抽象（2026-11-07）
 * <p>
 * 同一套 BFS/判定逻辑可运行在两种数据源上：
 * - {@link DbReachabilityDataProvider}：focused 小库（H2，人工深挖/SQL 查证场景）
 * - {@link com.adrninistrator.jacg.compatibility.nodb.NoDbReachabilityDataProvider}：已有方法级解析产物的轻量索引（自动深挖场景，避免重复解析）
 *
 * @author adrninistrator
 * @date 2026/11/7
 */
public interface ReachabilityDataProvider {

    /**
     * 查询缺失类成员的使用点（callee 完整方法\tcaller 完整方法）
     */
    List<Map<String, String>> queryUsagePoints(Map<String, String> missingSimpleToFullMap);

    /**
     * 查询使用指定注解的方法（返回 fullMethod\tannotationName）
     */
    List<String> queryMethodsByAnnotation(Set<String> annotationNameSet);

    /**
     * 查询方法上的框架入口注解
     */
    List<String> queryEntryAnnotations(String method);

    /**
     * 查询方法上的条件装配守护注解，无匹配返回 null
     */
    String queryConditionalGuardInfo(String method);

    /**
     * 查询方法所属类为应用 jar 时的 jar 路径，否则返回 null
     */
    String queryMethodJarPath(String method);

    /**
     * 查询方法的全部调用方
     */
    List<String> queryCallers(String method);

    /**
     * 类是否存在（用于判断入口注解类是否在目标环境/小库中缺失）
     */
    boolean classExists(String className);
}