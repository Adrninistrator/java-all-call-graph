package com.adrninistrator.jacg.compatibility.handler;

import com.adrninistrator.jacg.compatibility.trace.ClassUpstreamTracer;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4JarInfo;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4MethodCall;
import com.adrninistrator.jacg.handler.methodcall.MethodCallHandler;
import org.apache.commons.lang3.StringUtils;

import java.util.ArrayDeque;
import java.util.Deque;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * 方法级调用点可达性统一实现（2026-11-15）
 * <p>
 * 从调用点/字段使用点所在方法沿 method_call 向上追溯：
 * - 命中非 /lib/ 的应用 jar 调用方 → 项目类可达；
 * - 无调用方 / 达到深度上限仍未到达 → 不可达或证据不足。
 * <p>
 * 原先 CalleeMethodCheckHandler 与 UsedOtherFieldCheckHandler 各自维护一份逐行相同的 BFS，此处合并。
 * 无主库版本数据源不同，仍保留在 CompatNoDbResultWriter/ReachabilityDataProvider 中。
 *
 * @author adrninistrator
 * @since 4.1.2.2
 */
public final class MethodReachabilityTracer {

    private MethodReachabilityTracer() {
    }

    /**
     * @param methodHash            起始方法 hash（调用方方法/字段使用点方法）
     * @param methodCallHandler     方法调用查询
     * @param jarInfoMap            jarNum → jar 信息（可为 null）
     * @param methodReachabilityCache 方法 hash → 判定结果缓存
     * @return 判定文本
     */
    public static String trace(String methodHash, MethodCallHandler methodCallHandler,
                               Map<Integer, WriteDbData4JarInfo> jarInfoMap,
                               Map<String, String> methodReachabilityCache) {
        if (StringUtils.isBlank(methodHash)) {
            return "证据不足（缺少方法HASH）";
        }
        String cached = methodReachabilityCache.get(methodHash);
        if (cached != null) {
            return cached;
        }
        Set<String> visited = new HashSet<>();
        visited.add(methodHash);
        Deque<String> queue = new ArrayDeque<>();
        queue.add(methodHash);
        int depth = 0;
        boolean foundCaller = false;
        while (!queue.isEmpty() && depth++ < ClassUpstreamTracer.DEFAULT_MAX_TRACE_DEPTH) {
            int size = queue.size();
            for (int i = 0; i < size; i++) {
                String currentHash = queue.poll();
                List<WriteDbData4MethodCall> callerList = methodCallHandler.queryMethodCallByCalleeHash(currentHash);
                if (callerList == null || callerList.isEmpty()) {
                    continue;
                }
                foundCaller = true;
                for (WriteDbData4MethodCall caller : callerList) {
                    WriteDbData4JarInfo jarInfo = jarInfoMap == null ? null : jarInfoMap.get(caller.getCallerJarNum());
                    if (jarInfo != null && !jarInfo.getJarFullPath().replace('\\', '/').contains("/lib/")) {
                        methodReachabilityCache.put(methodHash, "项目类可达");
                        return "项目类可达";
                    }
                    String nextHash = caller.getCallerMethodHash();
                    if (StringUtils.isNotBlank(nextHash) && visited.add(nextHash)) {
                        queue.add(nextHash);
                    }
                }
            }
        }
        String verdict = foundCaller
                ? "不可达（未追溯到项目类）"
                : "不可达/证据不足（全图零调用方或方法边缺失）";
        methodReachabilityCache.put(methodHash, verdict);
        return verdict;
    }
}