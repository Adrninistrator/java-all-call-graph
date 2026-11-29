package com.adrninistrator.jacg.compatibility.nodb;

import com.adrninistrator.jacg.compatibility.handler.ReachabilityDataProvider;
import org.apache.commons.lang3.StringUtils;

import java.io.File;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * 基于无主库查询索引的轻量可达性数据源（2026-11-15）
 * <p>
 * 与 {@link NoDbReachabilityDataProvider} 的区别：
 * - 调用图复用检查阶段已构建的 {@link CompatNoDbQueryIndex}，不再构建 method_call CSR（避免约 800MB 堆）；
 * - 注解索引复用 {@link NoDbMethodAnnotationIndex}；
 * - 主要供 b.2/c.2 结果文件输出路径证据使用（FocusedReachabilityAnalyzer.analyzeMethod）。
 *
 * @author adrninistrator
 * @date 2026/11/15
 */
public class NoDbQueryReachabilityDataProvider implements ReachabilityDataProvider {

    private final CompatNoDbIndex index;
    private final CompatNoDbQueryIndex queryIndex;
    private final NoDbMethodAnnotationIndex methodAnnotationIndex;
    // 方法调用方缓存
    private final Map<String, List<String>> callerCache = new HashMap<>(1 << 11);

    public NoDbQueryReachabilityDataProvider(CompatNoDbIndex index, CompatNoDbQueryIndex queryIndex,
                                             File parserOutputDir) {
        this.index = index;
        this.queryIndex = queryIndex;
        this.methodAnnotationIndex = new NoDbMethodAnnotationIndex(parserOutputDir);
    }

    @Override
    public List<Map<String, String>> queryUsagePoints(Map<String, String> missingSimpleToFullMap) {
        // 仅 analyzeMethod 使用本数据源；使用点查询由检查流程自身完成
        return Collections.emptyList();
    }

    @Override
    public List<String> queryMethodsByAnnotation(Set<String> annotationNameSet) {
        return methodAnnotationIndex.queryMethodsByAnnotation(annotationNameSet);
    }

    @Override
    public List<String> queryEntryAnnotations(String method) {
        return methodAnnotationIndex.queryEntryAnnotations(method);
    }

    @Override
    public String queryConditionalGuardInfo(String method) {
        return methodAnnotationIndex.queryConditionalGuardInfo(method);
    }

    @Override
    public String queryMethodJarPath(String method) {
        String className = StringUtils.substringBefore(method, ":");
        if (!index.isAppClass(className)) {
            return null;
        }
        return index.getClassJarPath(className);
    }

    @Override
    public List<String> queryCallers(String method) {
        List<String> cached = callerCache.get(method);
        if (cached != null) {
            return cached;
        }
        List<String> result = queryIndex.queryCallerFullMethodsByCalleeFullMethod(method);
        if (result == null) {
            result = Collections.emptyList();
        }
        callerCache.put(method, result);
        return result;
    }

    @Override
    public boolean classExists(String className) {
        return index.classExists(className);
    }
}