package com.adrninistrator.jacg.compatibility.trace;

import com.adrninistrator.jacg.dboper.DbOperWrapper;
import com.adrninistrator.jacg.dto.compatibility.UpstreamTraceNode;
import com.adrninistrator.jacg.dto.compatibility.UpstreamTraceResult;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4ClassInfo;
import com.adrninistrator.jacg.handler.classes.ClassInfoHandler;
import com.adrninistrator.javacg2.util.JavaCG2Util;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedList;
import java.util.List;
import java.util.Map;
import java.util.Queue;
import java.util.Set;

/**
 * @author adrninistrator
 * @date 2026/8/7
 * @description: 类向上追溯器，判断指定类（缺失类的直接引用方）是否会被当前项目的类（直接或间接）依赖，并给出命中链
 * 语义：找到被依赖的类b不存在时，从调用类a（直接依赖b的类）向上查找a的间接依赖关系，
 * 判断a是否会被当前项目的类依赖（存在 项目类P→…→a→b 的链则b的缺失对项目有影响）
 *
 * 实现方式（支持大规模记录）：
 * - precompute()：从全部项目类出发，沿引用方向做一次全局BFS，得到"可从项目类到达"的类集合与父指针森林
 *   （一次遍历，避免对每个引用方单独BFS导致的大规模耗时）
 * - trace()：O(1)判断命中；命中链 = 项目顶点→…→最近项目类（森林路径）→…→引用方；
 *   项目顶点通过在"仅项目类"子图上向上爬升得到（项目类数量小，有缓存）
 * 设计约束（见 prompt/依赖库兼容性问题分析优化/01_需求与总体方案.md（原优化建议.md 的 3.4/6.5 节））：
 * - 在数据库上查询，不解析类依赖关系树文件
 * - visited 集合 + 深度上限 + 结论缓存；自引用固定忽略
 */
public class ClassUpstreamTracer {
    private static final Logger logger = LoggerFactory.getLogger(ClassUpstreamTracer.class);

    // 默认追溯深度上限
    public static final int DEFAULT_MAX_TRACE_DEPTH = 15;

    private final ClassInfoHandler classInfoHandler;

    // 追溯深度上限（项目子图向上爬升时使用）
    private final int maxTraceDepth;

    // 项目类所在的jar文件序号集合
    private Set<Integer> projectJarNumSet;

    // 全局预计算是否已执行
    private boolean precomputed = false;

    // 可从项目类到达（被项目类直接或间接依赖）的类集合
    private final Set<String> reachableClassSet = new HashSet<>();

    // 全局森林父指针，key: 类唯一类名，value: 更靠近项目侧的父类（发现它的类）
    private final Map<String, String> globalParentMap = new HashMap<>();

    // 唯一类名对应的完整类名
    private final Map<String, String> fullClassNameMap = new HashMap<>();

    // 是否项目类的缓存
    private final Map<String, Boolean> projectClassCache = new HashMap<>();

    /*
        项目类顶点爬升结果缓存
        key: 项目类唯一类名
        value: 从项目顶点到当前项目类的链（唯一类名列表，顶点在前）
     */
    private final Map<String, List<String>> projectApexChainCache = new HashMap<>();

    /*
        追溯结论缓存
        key: 直接引用方唯一类名
        value: 追溯结果
     */
    private final Map<String, UpstreamTraceResult> traceResultCache = new HashMap<>();

    public ClassUpstreamTracer(DbOperWrapper dbOperWrapper, Set<Integer> projectJarNumSet) {
        this(dbOperWrapper, projectJarNumSet, DEFAULT_MAX_TRACE_DEPTH);
    }

    public ClassUpstreamTracer(DbOperWrapper dbOperWrapper, Set<Integer> projectJarNumSet, int maxTraceDepth) {
        this.projectJarNumSet = projectJarNumSet;
        this.maxTraceDepth = maxTraceDepth;
        this.classInfoHandler = new ClassInfoHandler(dbOperWrapper);
    }

    /**
     * 全局预计算：从全部项目类出发沿引用方向做一次BFS，构建可达集合与父指针森林
     * 在首次 trace 时会自动调用，也可显式提前调用
     */
    public synchronized void precompute() {
        if (precomputed) {
            return;
        }
        if (projectJarNumSet == null || projectJarNumSet.isEmpty()) {
            // 无项目类时不进行追溯，避免空集合查询
            logger.warn("项目类jar序号为空，跳过类向上追溯预计算");
            precomputed = true;
            return;
        }
        long startTime = System.currentTimeMillis();

        // 查询全部项目类作为BFS种子
        List<WriteDbData4ClassInfo> projectClassInfoList = classInfoHandler.queryClassInfoByJarNums(projectJarNumSet);
        Queue<String> queue = new ArrayDeque<>();
        for (WriteDbData4ClassInfo classInfo : projectClassInfoList) {
            String uniqueClassName = classInfo.getSimpleClassName();
            if (reachableClassSet.add(uniqueClassName)) {
                queue.offer(uniqueClassName);
                fullClassNameMap.put(uniqueClassName, classInfo.getClassName());
                projectClassCache.put(uniqueClassName, Boolean.TRUE);
            }
        }
        logger.info("全局预计算开始，项目类数量 {}", queue.size());

        /*
            一次性加载全部类引用关系（两张表各一次查询），替代 BFS 中每个类两次查询。
            逐类查询在 291 jar 主库（class_info 约8.3万、class_reference 约79万）实测约 9.5 秒；
            批量加载约为其 1/3~1/2，且遍历顺序与原逐类查询一致（每个类的被引用类仍按唯一类名排序）。
            加载失败时回退为逐类查询，保证功能可用。
         */
        Map<String, Map<String, String>> allReferencedClassMap = null;
        // 批量加载峰值内存约 100–200MB（79万引用关系时），堆过小时回退逐类查询，避免 OOM
        long maxMemory = Runtime.getRuntime().maxMemory();
        if (maxMemory > 0 && maxMemory < 1024L * 1024 * 1024) {
            logger.warn("类引用关系批量加载预计需要约 100–200MB 内存，当前最大堆 {}MB，回退为逐类查询",
                    maxMemory / 1024 / 1024);
        } else {
            try {
                long batchStartTime = System.currentTimeMillis();
                allReferencedClassMap = classInfoHandler.queryAllReferencedClassesWithFullName();
                logger.info("类引用关系批量加载完毕，引用方类数量 {} 耗时 {}ms",
                        allReferencedClassMap.size(), System.currentTimeMillis() - batchStartTime);
            } catch (Exception e) {
                logger.warn("类引用关系批量加载失败，回退为逐类查询 ", e);
            }
        }
        Map<String, String> emptyReferencedClassMap = Collections.emptyMap();

        // 沿引用方向（类→被引用的类）全局BFS
        while (!queue.isEmpty()) {
            String currentClassName = queue.poll();
            Map<String, String> referencedClassMap;
            if (allReferencedClassMap != null) {
                referencedClassMap = allReferencedClassMap.getOrDefault(currentClassName, emptyReferencedClassMap);
            } else {
                referencedClassMap = classInfoHandler.queryReferencedClassesWithFullName(currentClassName);
            }
            for (Map.Entry<String, String> referencedEntry : referencedClassMap.entrySet()) {
                String referencedClass = referencedEntry.getKey();
                if (referencedClass.equals(currentClassName)) {
                    // 自引用固定忽略
                    continue;
                }
                if (!reachableClassSet.add(referencedClass)) {
                    // 已访问过
                    continue;
                }
                globalParentMap.put(referencedClass, currentClassName);
                fullClassNameMap.put(referencedClass, referencedEntry.getValue());
                queue.offer(referencedClass);
            }
        }

        precomputed = true;
        logger.info("全局预计算完毕，可达类数量 {} 耗时: {} 秒", reachableClassSet.size(), JavaCG2Util.getSpendSeconds(startTime));
    }

    /**
     * 判断直接引用方是否会被当前项目的类（直接或间接）依赖，并返回命中链
     *
     * @param referrerUniqueClassName 直接引用方（调用类）的唯一类名
     * @return 追溯结果（含最顶层项目类与命中链）
     */
    public UpstreamTraceResult trace(String referrerUniqueClassName) {
        UpstreamTraceResult cachedResult = traceResultCache.get(referrerUniqueClassName);
        if (cachedResult != null) {
            return cachedResult;
        }

        UpstreamTraceResult result = doTrace(referrerUniqueClassName);
        traceResultCache.put(referrerUniqueClassName, result);
        return result;
    }

    private UpstreamTraceResult doTrace(String referrerUniqueClassName) {
        if (!precomputed) {
            precompute();
        }

        if (!reachableClassSet.contains(referrerUniqueClassName)) {
            // 引用方不可从项目类到达，未被项目依赖
            return UpstreamTraceResult.genNotHitResult();
        }

        // 沿森林父指针向上走到最近的项目类（种子类无父指针）
        List<String> downPathList = new LinkedList<>();
        String node = referrerUniqueClassName;
        String nearestProjectClass = referrerUniqueClassName;
        while (node != null) {
            downPathList.add(0, node);
            String parent = globalParentMap.get(node);
            if (parent == null) {
                nearestProjectClass = node;
            }
            node = parent;
        }

        // 从最近的项目类向上爬升到项目顶点（仅项目类子图，带缓存）
        List<String> apexChainList = climbToProjectApex(nearestProjectClass);

        // 组合完整命中链：项目顶点>…>最近项目类>…>直接引用方
        List<String> chainList = new ArrayList<>(apexChainList.size() + downPathList.size());
        chainList.addAll(apexChainList);
        // downPathList 首元素为最近项目类，与 apexChainList 尾元素重复，跳过
        for (int i = 1; i < downPathList.size(); i++) {
            chainList.add(downPathList.get(i));
        }

        List<UpstreamTraceNode> chainNodeList = new ArrayList<>(chainList.size());
        for (String chainClassName : chainList) {
            chainNodeList.add(new UpstreamTraceNode(chainClassName, fullClassNameMap.getOrDefault(chainClassName, chainClassName)));
        }
        String hitChain = String.join(">", chainList);

        String topUniqueClassName = chainList.get(0);
        String topClassName = fullClassNameMap.getOrDefault(topUniqueClassName, topUniqueClassName);
        return UpstreamTraceResult.genHitResult(topUniqueClassName, topClassName, hitChain, chainNodeList, chainList.size() - 1);
    }

    // 从指定项目类向上爬升到项目顶点（仅经过项目类），返回从顶点出发的链（顶点在前）
    private List<String> climbToProjectApex(String projectClassName) {
        List<String> cachedChain = projectApexChainCache.get(projectClassName);
        if (cachedChain != null) {
            return cachedChain;
        }

        // 仅项目类子图上向上BFS（查引用方）
        Map<String, String> parentMap = new HashMap<>();
        Map<String, Integer> depthMap = new HashMap<>();
        Queue<String> queue = new ArrayDeque<>();
        queue.offer(projectClassName);
        depthMap.put(projectClassName, 0);

        String apexClassName = projectClassName;
        int apexDepth = 0;
        while (!queue.isEmpty()) {
            String currentClassName = queue.poll();
            int currentDepth = depthMap.get(currentClassName);
            if (currentDepth > apexDepth) {
                apexClassName = currentClassName;
                apexDepth = currentDepth;
            }
            if (currentDepth >= maxTraceDepth) {
                continue;
            }
            List<String> referencingClasses = classInfoHandler.queryReferencingClasses(currentClassName);
            for (String referencingClass : referencingClasses) {
                if (referencingClass.equals(currentClassName)) {
                    // 自引用固定忽略
                    continue;
                }
                if (depthMap.putIfAbsent(referencingClass, currentDepth + 1) != null) {
                    continue;
                }
                if (!checkProjectClass(referencingClass)) {
                    // 仅经过项目类
                    continue;
                }
                parentMap.put(referencingClass, currentClassName);
                queue.offer(referencingClass);
            }
        }

        // 从顶点回溯到当前项目类
        List<String> chainList = new LinkedList<>();
        String node = apexClassName;
        while (node != null) {
            chainList.add(node);
            node = parentMap.get(node);
        }
        projectApexChainCache.put(projectClassName, chainList);
        return chainList;
    }

    // 判断指定类是否项目类（带缓存）
    private boolean checkProjectClass(String uniqueClassName) {
        Boolean cachedResult = projectClassCache.get(uniqueClassName);
        if (cachedResult != null) {
            return cachedResult;
        }

        WriteDbData4ClassInfo classInfo = classInfoHandler.queryClassInfoBySCN(uniqueClassName);
        boolean result = classInfo != null && projectJarNumSet.contains(classInfo.getJarNum());
        projectClassCache.put(uniqueClassName, result);
        return result;
    }

    /**
     * 获取追溯结论缓存大小
     *
     * @return
     */
    public int getTraceResultCacheSize() {
        return traceResultCache.size();
    }

    /**
     * 获取全局预计算后可达的类数量
     *
     * @return
     */
    public int getReachableClassNum() {
        return reachableClassSet.size();
    }
}
