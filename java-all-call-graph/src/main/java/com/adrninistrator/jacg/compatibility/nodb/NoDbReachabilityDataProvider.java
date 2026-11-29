package com.adrninistrator.jacg.compatibility.nodb;

import com.adrninistrator.jacg.compatibility.handler.ReachabilityDataProvider;

import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * 基于无主库轻量索引的可达性数据源（2026-11-07）
 * <p>
 * 自动深挖场景使用：数据来自已有方法级解析产物，不需要为判定重新解析 jar + 写 focused H2。
 * 查询语义与 {@link com.adrninistrator.jacg.compatibility.handler.DbReachabilityDataProvider} 对齐；
 * 索引覆盖全部被解析 jar，可能比 focused 小库（仅选中 jar）多出使用点/调用方（不会少）。
 *
 * @author adrninistrator
 * @date 2026/11/7
 */
public class NoDbReachabilityDataProvider implements ReachabilityDataProvider {

    private final CompatNoDbReachabilityIndex index;

    // 查询缓存（同一单元多使用点共享）
    private final Map<String, List<String>> callerCache = new HashMap<>(1024);
    private final Map<String, List<String>> entryAnnotationCache = new HashMap<>(1024);
    private final Map<String, String> guardAnnotationCache = new HashMap<>(1024);
    private final Map<String, String> jarPathCache = new HashMap<>(1024);

    public NoDbReachabilityDataProvider(CompatNoDbReachabilityIndex index) {
        this.index = index;
    }

    @Override
    public List<Map<String, String>> queryUsagePoints(Map<String, String> missingSimpleToFullMap) {
        List<Map<String, String>> resultList = new ArrayList<>();
        Map<String, Set<String>> usagePointMap = index.queryUsagePoints(missingSimpleToFullMap);
        for (Map.Entry<String, Set<String>> entry : usagePointMap.entrySet()) {
            String calleeFullMethod = entry.getKey();
            for (String callerFullMethod : entry.getValue()) {
                Map<String, String> usagePoint = new HashMap<>(2);
                usagePoint.put("callee", calleeFullMethod);
                usagePoint.put("caller", callerFullMethod);
                resultList.add(usagePoint);
            }
        }
        return resultList;
    }

    @Override
    public List<String> queryMethodsByAnnotation(Set<String> annotationNameSet) {
        return index.queryMethodsByAnnotation(annotationNameSet);
    }

    @Override
    public List<String> queryEntryAnnotations(String method) {
        List<String> cached = entryAnnotationCache.get(method);
        if (cached != null) {
            return cached;
        }
        List<String> result = index.queryEntryAnnotations(method);
        entryAnnotationCache.put(method, result);
        return result;
    }

    @Override
    public String queryConditionalGuardInfo(String method) {
        if (guardAnnotationCache.containsKey(method)) {
            return guardAnnotationCache.get(method);
        }
        String result = index.queryConditionalGuardInfo(method);
        guardAnnotationCache.put(method, result);
        return result;
    }

    @Override
    public String queryMethodJarPath(String method) {
        if (jarPathCache.containsKey(method)) {
            return jarPathCache.get(method);
        }
        String result = index.queryMethodJarPath(method);
        jarPathCache.put(method, result);
        return result;
    }

    @Override
    public List<String> queryCallers(String method) {
        List<String> cached = callerCache.get(method);
        if (cached != null) {
            return cached;
        }
        Set<String> callerSet = index.queryCallers(method);
        List<String> result = callerSet.isEmpty() ? Collections.emptyList() : new ArrayList<>(callerSet);
        callerCache.put(method, result);
        return result;
    }

    @Override
    public boolean classExists(String className) {
        return index.classExists(className);
    }
}