package com.adrninistrator.jacg.compatibility.handler;

import com.adrninistrator.jacg.compatibility.ReachabilityColumnFormatter;
import com.adrninistrator.jacg.compatibility.trace.ClassUpstreamTracer;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.conf.enums.ConfigCompatKeyEnum;
import com.adrninistrator.jacg.dboper.DbOperWrapper;
import com.adrninistrator.jacg.dto.compatibility.UsagePointReachability;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.HashMap;
import java.util.Map;

/**
 * 完整主库模式的 b.2/c.2 可达性路径列生成器（2026-11-16）
 * <p>
 * 复用 {@link FocusedReachabilityAnalyzer#analyzeMethod(String)} 与
 * {@link DbReachabilityDataProvider}，仅在完整主库检查模式下由 Handler 按需初始化。
 *
 * @author adrninistrator
 * @date 2026/11/16
 */
public class DbReachabilityColumnGenerator {

    private static final Logger logger = LoggerFactory.getLogger(DbReachabilityColumnGenerator.class);

    private final FocusedReachabilityAnalyzer reachabilityAnalyzer;
    private final Map<String, UsagePointReachability> resultCache = new HashMap<>(1024);

    public DbReachabilityColumnGenerator(DbOperWrapper dbOperWrapper, ConfigureWrapper configureWrapper) {
        Integer depthConfig = configureWrapper == null ? null
                : configureWrapper.getMainConfig(ConfigCompatKeyEnum.CKE_COMPAT_TRACE_DEPTH_LIMIT);
        int maxDepth = depthConfig == null ? ClassUpstreamTracer.DEFAULT_MAX_TRACE_DEPTH
                : (depthConfig <= 0 ? Integer.MAX_VALUE : depthConfig);
        this.reachabilityAnalyzer = new FocusedReachabilityAnalyzer(
                new DbReachabilityDataProvider(dbOperWrapper), null, maxDepth);
    }

    /**
     * 生成：终点类型/终点方法/终点依据/路径深度/路径
     */
    public String[] gen(String callerFullMethod) {
        UsagePointReachability cached = resultCache.get(callerFullMethod);
        if (cached == null) {
            try {
                cached = reachabilityAnalyzer.analyzeMethod(callerFullMethod);
            } catch (Exception e) {
                logger.warn("生成调用点可达性路径失败: {}", callerFullMethod, e);
            }
            if (cached == null) {
                return ReachabilityColumnFormatter.EMPTY_COLUMNS;
            }
            resultCache.put(callerFullMethod, cached);
        }
        return ReachabilityColumnFormatter.format(cached);
    }
}