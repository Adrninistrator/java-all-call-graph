package com.adrninistrator.jacg.compatibility.handler;

import com.adrninistrator.jacg.compatibility.CompatibilityCriticalAnnotationEnum;
import com.adrninistrator.jacg.compatibility.JarKindEnum;
import com.adrninistrator.jacg.compatibility.result.CompatResultRecord;
import com.adrninistrator.jacg.dboper.DbOperWrapper;
import com.adrninistrator.jacg.dto.compatibility.ReachabilityVerdict;
import com.adrninistrator.jacg.dto.compatibility.UsagePointReachability;
import com.adrninistrator.javacg2.util.JavaCG2Util;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Queue;
import java.util.Set;

/**
 * @author adrninistrator
 * @date 2026/9/13
 * @description: focused小库方法级可达性判定器（见 prompt/依赖库兼容性问题分析优化/12 文^ §4.5）
 * 从"缺失类的使用点"沿 method_call 向上 BFS，终点四分类（框架入口/应用入口/零调用方/深度耗尽），产出单元结论
 * 实例绑定一个 focused 小库（只读）；入口类归属需主库判定，构造时注入
 * 查询全部走索引：method_call.callee_simple_class_name（idx_mc_escn）、method_annotation.simple_class_name（idx_ma_scn）
 */
public class FocusedReachabilityAnalyzer {
    private static final Logger logger = LoggerFactory.getLogger(FocusedReachabilityAnalyzer.class);

    // 判定深度上限（<=0 不限制）
    private final int maxDepth;

    // 数据源（focused 小库 or 无主库轻量索引）
    private final ReachabilityDataProvider dataProvider;

    // 主库取证Handler（零调用方兜底复查"方法属应用jar"提示用；null=不复查）
    private final CompatibilityEvidenceHandler mainDbEvidenceHandler;

    /*
        方法级终点缓存
        key: 方法 full_method
        value: 终点分类（END_* 常量，非终点时为 null）
        同单元多使用点共享中间层
     */
    private final Map<String, String> methodEndCache;

    // 当前决策单元的缺失类集合：入口注解类本身缺失时，入口失效
    private final Set<String> currentUnitMissingClasses = new HashSet<>();

    /**
     * 兼容构造：使用 focused 小库作为数据源（人工深挖/SQL 查证场景）
     */
    public FocusedReachabilityAnalyzer(DbOperWrapper focusedDbOperWrapper,
                                       CompatibilityEvidenceHandler mainDbEvidenceHandler,
                                       int maxDepth) {
        this(new DbReachabilityDataProvider(focusedDbOperWrapper), mainDbEvidenceHandler, maxDepth);
    }

    /**
     * 通用构造：数据源由调用方决定（无主库轻量索引 / focused 小库）
     */
    public FocusedReachabilityAnalyzer(ReachabilityDataProvider dataProvider,
                                       CompatibilityEvidenceHandler mainDbEvidenceHandler,
                                       int maxDepth) {
        this.dataProvider = dataProvider;
        this.mainDbEvidenceHandler = mainDbEvidenceHandler;
        this.maxDepth = maxDepth;
        this.methodEndCache = new HashMap<>(1024);
    }

    /**
     * 对一组单元记录执行可达性判定（单元粒度调用）
     *
     * @param unitKey     决策单元key（优先级|顶层入口类|缺失根包）
     * @param unitRecords 单元记录列表
     * @return 单元可达性判定结论
     */
    public ReachabilityVerdict analyze(String unitKey, List<CompatResultRecord> unitRecords) {
        long startTime = System.currentTimeMillis();
        List<UsagePointReachability> usagePointList = new ArrayList<>();

        // ① 关键注解单元短路（已知影响）：缺失类为关键注解（P1，如javax/jakarta的PostConstruct/PreDestroy/Resource）时，
        //    注解类缺失=框架无法识别注解=被注解的自动执行方法不会执行——影响已知，无需方法级可达性判定
        //    （注解的消费方是框架反射机制，静态调用图必然"零调用方"，BFS会被误判为死代码/降级——与已知影响冲突）
        if (isCriticalAnnotationUnit(unitRecords)) {
            return genCriticalAnnotationVerdict(unitKey, unitRecords, usagePointList, startTime);
        }

        // ② 收集缺失类的唯一类名与完整类名映射
        currentUnitMissingClasses.clear();
        for (CompatResultRecord record : unitRecords) {
            currentUnitMissingClasses.add(record.getEeClassName());
        }
        Map<String, String> missingSimpleToFullMap = genMissingSimpleToFullMap(unitRecords);
        if (missingSimpleToFullMap.isEmpty()) {
            return new ReachabilityVerdict(unitKey, ReachabilityVerdict.VERDICT_INCONCLUSIVE,
                    ReachabilityVerdict.genVerdictText(ReachabilityVerdict.VERDICT_INCONCLUSIVE),
                    usagePointList, System.currentTimeMillis() - startTime);
        }

        // ② 查询缺失类成员的使用点（调用缺失类方法的方法）
        List<Map<String, String>> usagePointRawList = dataProvider.queryUsagePoints(missingSimpleToFullMap);
        if (usagePointRawList.isEmpty()) {
            return new ReachabilityVerdict(unitKey, ReachabilityVerdict.VERDICT_INCONCLUSIVE,
                    "静态证据不足（小库中未查到缺失类成员的调用点——缺失类方法未被调用，或链校验未通过需先补jar重跑）",
                    usagePointList, System.currentTimeMillis() - startTime);
        }

        // ③ 对每个使用点向上 BFS 判定
        for (Map<String, String> usagePointRaw : usagePointRawList) {
            String missingMember = usagePointRaw.get("callee");
            String usageMethod = usagePointRaw.get("caller");
            usagePointList.add(analyzeUsagePoint(missingMember, usageMethod));
        }

        // ④ 单元聚合
        String verdict = aggregateVerdict(usagePointList);
        return new ReachabilityVerdict(unitKey, verdict, ReachabilityVerdict.genVerdictText(verdict),
                usagePointList, System.currentTimeMillis() - startTime);
    }

    // 判断是否为关键注解单元（全部记录的缺失类均命中关键注解枚举——P1单元，如javax/jakarta的PostConstruct/PreDestroy/Resource）
    private boolean isCriticalAnnotationUnit(List<CompatResultRecord> unitRecords) {
        if (JavaCG2Util.isCollectionEmpty(unitRecords)) {
            return false;
        }
        for (CompatResultRecord record : unitRecords) {
            if (!CompatibilityCriticalAnnotationEnum.match(record.getEeClassName())) {
                return false;
            }
        }
        return true;
    }

    /*
        生成关键注解缺失的已知影响判定（短路，不做BFS）：
        查询小库中使用这些注解的方法（受影响的自动执行方法），每个方法一条"已知影响"使用点记录
        查不到受影响方法时结论不变（影响仍已知），仅缺少方法级明细
     */
    private ReachabilityVerdict genCriticalAnnotationVerdict(String unitKey, List<CompatResultRecord> unitRecords,
                                                             List<UsagePointReachability> usagePointList, long startTime) {
        // 收集缺失的关键注解类名（去重）
        Set<String> annotationNameSet = new LinkedHashSet<>();
        for (CompatResultRecord record : unitRecords) {
            annotationNameSet.add(record.getEeClassName());
        }

        // 查询小库中使用这些注解的方法（受影响的自动执行方法）
        List<String> affectedMethodList = dataProvider.queryMethodsByAnnotation(annotationNameSet);
        for (String affectedMethod : affectedMethodList) {
            String annotationName = StringUtils.substringAfterLast(affectedMethod, "\t");
            String fullMethod = StringUtils.substringBefore(affectedMethod, "\t");
            usagePointList.add(new UsagePointReachability(fullMethod, annotationName,
                    UsagePointReachability.END_TYPE_KNOWN_IMPACT, fullMethod,
                    "注解类缺失，框架无法识别该注解，方法不会被调起", 0, Collections.singletonList(fullMethod)));
        }
        logger.info("关键注解单元短路判定（已知影响）: unitKey={}, 缺失注解 {}, 小库受影响方法 {} 个",
                unitKey, StringUtils.join(annotationNameSet, "，"), usagePointList.size());

        return new ReachabilityVerdict(unitKey, ReachabilityVerdict.VERDICT_KNOWN_IMPACT,
                ReachabilityVerdict.genVerdictText(ReachabilityVerdict.VERDICT_KNOWN_IMPACT)
                        + (usagePointList.isEmpty() ? "（小库中未查到使用该注解的方法，受影响方法明细缺失，结论不受影响）" : ""),
                usagePointList, System.currentTimeMillis() - startTime);
    }

    // 生成缺失类 唯一类名→完整类名 映射（唯一类名通过主库查询，缺失类不在小库）
    private Map<String, String> genMissingSimpleToFullMap(List<CompatResultRecord> unitRecords) {
        Map<String, String> resultMap = new LinkedHashMap<>();
        Set<String> fullClassNameSet = new LinkedHashSet<>();
        for (CompatResultRecord record : unitRecords) {
            fullClassNameSet.add(record.getEeClassName());
        }
        // 缺失类不在小库（也不在主库），唯一类名按 JACG 约定生成：完整类名最后一个点之后的部分（内部类 $ 不变）
        for (String fullClassName : fullClassNameSet) {
            String simpleClassName = StringUtils.substringAfterLast(fullClassName, ".");
            resultMap.put(simpleClassName, fullClassName);
            // 唯一类名重复时（如同名工具类的不同主版本包）method_call 等表存储完整类名，两种形式都作为查询键
            resultMap.put(fullClassName, fullClassName);
        }
        return resultMap;
    }

    /**
     * 对指定方法做向上可达性判定（供 D10 query_call_chain 的 up 方向复用）
     *
     * @param fullMethod 起始完整方法
     * @return 可达性结果（终点类型/依据/路径）
     */
    public UsagePointReachability analyzeMethod(String fullMethod) {
        // 单方法查询没有“单元缺失类”上下文，避免复用上一次 analyze 的集合
        currentUnitMissingClasses.clear();
        return analyzeUsagePoint(fullMethod, fullMethod);
    }

    // 对一个使用点向上 BFS：收集全部可达终点，选最强（框架入口 > 应用入口 > 零调用方 > 深度耗尽）
    // 多路径多终点不早退（早退会被先弹出的死分支误导，放弃活分支——案例教训）
    private UsagePointReachability analyzeUsagePoint(String missingMember, String usageMethod) {
        Set<String> visited = new HashSet<>();
        // BFS 队列：(当前方法, 深度)
        Queue<Object[]> queue = new ArrayDeque<>();
        // 父指针：key: 当前方法, value: 父方法（更靠近使用点的一侧）
        Map<String, String> parentMap = new HashMap<>();
        queue.offer(new Object[]{usageMethod, 0});
        visited.add(usageMethod);

        // 终点记录列表：[终点类型, 终点方法, 深度]
        List<Object[]> terminalList = new ArrayList<>();
        boolean depthExhausted = false;
        // 深度耗尽/闭环时保留最深访问方法，避免返回 usageMethod/pathDepth=0 误导读者
        String deepestMethod = usageMethod;
        int deepestDepth = 0;

        while (!queue.isEmpty()) {
            Object[] element = queue.poll();
            String current = (String) element[0];
            int depth = (Integer) element[1];
            if (depth >= deepestDepth) {
                deepestDepth = depth;
                deepestMethod = current;
            }

            // 终点分类判定（缓存，允许缓存null非终点）
            String endType;
            if (methodEndCache.containsKey(current)) {
                endType = methodEndCache.get(current);
            } else {
                endType = classifyMethod(current);
                methodEndCache.put(current, endType);
            }
            if (endType != null) {
                // 命中终点（框架入口/应用入口/零调用方）：记录，不向上扩展（终点即入口/断点）
                terminalList.add(new Object[]{endType, current, depth});
                continue;
            }
            if (maxDepth > 0 && depth >= maxDepth) {
                depthExhausted = true;
                continue;
            }
            // 向上扩展：查当前方法的全部调用方
            List<String> callerList = dataProvider.queryCallers(current);
            if (callerList.isEmpty()) {
                // 兜底（classifyMethod 判过零调用方，正常不会到这）
                terminalList.add(new Object[]{UsagePointReachability.END_TYPE_NO_CALLER, current, depth});
                continue;
            }
            for (String caller : callerList) {
                if (visited.add(caller)) {
                    parentMap.put(caller, current);
                    queue.offer(new Object[]{caller, depth + 1});
                }
            }
        }

        // 选最强终点：框架入口 > 应用入口 > 零调用方 > 深度耗尽
        if (!terminalList.isEmpty()) {
            Object[] best = null;
            int bestRank = -1;
            for (Object[] terminal : terminalList) {
                int rank = genTerminalRank((String) terminal[0]);
                if (rank > bestRank) {
                    bestRank = rank;
                    best = terminal;
                }
            }
            return genUsagePointResult(missingMember, usageMethod, (String) best[1], (String) best[0], (Integer) best[2], parentMap);
        }
        if (depthExhausted) {
            return genDepthResult(missingMember, usageMethod, deepestMethod, deepestDepth, true, parentMap);
        }
        // 可达区域全部访问完仍无终点（闭环区域）：保留最深访问方法，不返回 usageMethod/depth=0
        return genDepthResult(missingMember, usageMethod, deepestMethod, deepestDepth, false, parentMap);
    }

    private UsagePointReachability genDepthResult(String missingMember, String usageMethod, String endMethod,
                                                   int depth, boolean depthExhausted, Map<String, String> parentMap) {
        List<String> path = buildPath(endMethod, parentMap);
        String reason = depthExhausted ? "深度耗尽@" + maxDepth : "闭环区域（未找到入口，最深@" + depth + "）";
        return new UsagePointReachability(usageMethod, missingMember,
                UsagePointReachability.END_TYPE_DEPTH_EXHAUSTED, endMethod,
                reason + "，最深路径：" + StringUtils.join(path, " -> "), depth, path);
    }

    private List<String> buildPath(String endMethod, Map<String, String> parentMap) {
        List<String> path = new ArrayList<>();
        String node = endMethod;
        while (node != null) {
            path.add(node);
            node = parentMap.get(node);
        }
        return path;
    }

    // 终点类型强度排序：框架入口(3) > 应用入口(2) > 零调用方(1) > 其^（0）
    private int genTerminalRank(String endType) {
        switch (endType) {
            case UsagePointReachability.END_TYPE_FRAMEWORK:
                return 4;
            case UsagePointReachability.END_TYPE_ENTRY_INVALID:
                return 3;
            case UsagePointReachability.END_TYPE_APP:
                return 2;
            case UsagePointReachability.END_TYPE_NO_CALLER:
                return 1;
            default:
                return 0;
        }
    }

    // 生成一个使用点的判定结果（endMethod 的终点依据在 classifyMethod 时一并缓存）
    private UsagePointReachability genUsagePointResult(String missingMember, String usageMethod, String endMethod,
                                                       String endType, int depth, Map<String, String> parentMap) {
        // 回溯路径：终点 → … → 使用点
        List<String> path = buildPath(endMethod, parentMap);
        String endEvidence = genEndEvidence(endMethod, endType);
        return new UsagePointReachability(usageMethod, missingMember, endType, endMethod, endEvidence, depth, path);
    }

    // 终点依据缓存（与 methodEndCache 对应：endMethod → 依据）
    private final Map<String, String> endEvidenceCache = new HashMap<>(256);

    // 生成终点依据文本
    private String genEndEvidence(String endMethod, String endType) {
        String cached = endEvidenceCache.get(endMethod);
        if (cached != null) {
            return cached;
        }
        String evidence = doGenEndEvidence(endMethod, endType);
        endEvidenceCache.put(endMethod, evidence);
        return evidence;
    }

    private String doGenEndEvidence(String endMethod, String endType) {
        switch (endType) {
            case UsagePointReachability.END_TYPE_FRAMEWORK:
                List<String> annotationList = dataProvider.queryEntryAnnotations(endMethod);
                String entryEvidence = annotationList.isEmpty() ? "入口注解" : StringUtils.join(annotationList, "，");
                // 条件装配守护检查：终点方法带@ConditionalOnProperty/@Profile时补充守护提示（不影响可达判定本身）
                String guardInfo = dataProvider.queryConditionalGuardInfo(endMethod);
                return guardInfo == null ? entryEvidence : entryEvidence + "；⚠有条件装配守护：" + guardInfo;
            case UsagePointReachability.END_TYPE_ENTRY_INVALID:
                List<String> entryAnnotations = dataProvider.queryEntryAnnotations(endMethod);
                String invalidAnnotation = entryAnnotations.isEmpty() ? "入口注解" : entryAnnotations.get(0);
                return "入口失效（注解类缺失：" + StringUtils.substringBefore(invalidAnnotation, "（") + "）";
            case UsagePointReachability.END_TYPE_APP:
                String jarPath = dataProvider.queryMethodJarPath(endMethod);
                return jarPath != null ? "应用jar：" + jarPath : "应用jar";
            case UsagePointReachability.END_TYPE_NO_CALLER:
                String noCallerEvidence = "全图无调用方（死代码或反射/SPI入口）";
                if (mainDbEvidenceHandler != null) {
                    String className = StringUtils.substringBefore(endMethod, ":");
                    try {
                        Map<String, JarKindEnum> kindMap = mainDbEvidenceHandler.queryClassJarKindList(Collections.singletonList(className));
                        if (kindMap.get(className) == JarKindEnum.APP_JAR) {
                            return noCallerEvidence + "（属应用jar，调用方可能在库外——建议主库复查或启用应用jar扩展）";
                        }
                    } catch (Exception ignore) {
                        // 主库复查失败不影响判定
                    }
                }
                return noCallerEvidence;
            default:
                return "深度超过上限" + maxDepth;
        }
    }

    // 终点分类（返回 END_TYPE_* 常量；非终点返回 null 继续 BFS）
    private String classifyMethod(String method) {
        // a. 框架入口：方法注解命中；入口注解类本身缺失时入口失效，不能按框架入口判定
        List<String> annotationList = dataProvider.queryEntryAnnotations(method);
        if (!annotationList.isEmpty()) {
            for (String annotation : annotationList) {
                String annotationName = StringUtils.substringBefore(annotation, "（");
                if (currentUnitMissingClasses.contains(annotationName)) {
                    return UsagePointReachability.END_TYPE_ENTRY_INVALID;
                }
                // 关键注解（PostConstruct/Resource 等）本身不存在时，框架不会识别该入口
                if (CompatibilityCriticalAnnotationEnum.match(annotationName) && !dataProvider.classExists(annotationName)) {
                    return UsagePointReachability.END_TYPE_ENTRY_INVALID;
                }
            }
            return UsagePointReachability.END_TYPE_FRAMEWORK;
        }
        // b. 应用入口：方法所属类在小库中属应用jar（小库无应用jar时自然不触发）
        String jarPath = dataProvider.queryMethodJarPath(method);
        if (jarPath != null) {
            return UsagePointReachability.END_TYPE_APP;
        }
        // c. 零调用方：查调用方为空
        List<String> callerList = dataProvider.queryCallers(method);
        if (callerList.isEmpty()) {
            return UsagePointReachability.END_TYPE_NO_CALLER;
        }
        // 非终点，BFS 继续
        return null;
    }

    // 单元聚合结论（与 query_call_chain 共用同一口径）
    private String aggregateVerdict(List<UsagePointReachability> usagePointList) {
        return ReachabilityVerdict.aggregateVerdict(usagePointList);
    }
}
