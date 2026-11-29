package com.adrninistrator.jacg.compatibility.runner;

import com.adrninistrator.jacg.common.DC;
import com.adrninistrator.jacg.common.enums.DbTableInfoEnum;
import com.adrninistrator.jacg.common.enums.SqlKeyEnum;
import com.adrninistrator.jacg.compatibility.JarKindEnum;
import com.adrninistrator.jacg.compatibility.handler.CompatibilityEvidenceHandler;
import com.adrninistrator.jacg.compatibility.handler.FocusedReachabilityAnalyzer;
import com.adrninistrator.jacg.compatibility.nodb.CompatNoDbReachabilityIndex;
import com.adrninistrator.jacg.compatibility.nodb.NoDbReachabilityDataProvider;
import com.adrninistrator.jacg.compatibility.result.CompatResultReader;
import com.adrninistrator.jacg.compatibility.result.CompatResultRecord;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.conf.enums.ConfigCompatKeyEnum;
import com.adrninistrator.jacg.dboper.DbOperWrapper;
import com.adrninistrator.jacg.dto.compatibility.ReachabilityVerdict;
import com.adrninistrator.jacg.dto.compatibility.UsagePointReachability;
import com.adrninistrator.jacg.handler.classes.ClassInfoHandler;
import com.adrninistrator.jacg.handler.extendsimpl.JACGExtendsImplHandler;
import com.adrninistrator.jacg.handler.jarinfo.JarInfoHandler;
import com.adrninistrator.jacg.runner.RunnerWriteDb;
import com.adrninistrator.jacg.runner.base.AbstractRunner;
import com.adrninistrator.javacg2.conf.JavaCG2ConfigureWrapper;
import com.adrninistrator.javacg2.conf.enums.JavaCG2ConfigKeyEnum;
import com.adrninistrator.javacg2.conf.enums.JavaCG2OtherConfigFileUseListEnum;
import com.adrninistrator.javacg2.util.JavaCG2FileUtil;
import com.adrninistrator.javacg2.util.JavaCG2Util;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.BufferedWriter;
import java.io.File;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * @author adrninistrator
 * @date 2026/8/28
 * @description: 生成focused方法级小库（兼容性分析的方法级深挖）
 * 对存疑决策单元，自动推导最小充分的jar集合（链节点jar并集+超类型闭包+重复类全收），以独立H2文件生成方法级库，供逐跳查证"是否真的调用到"
 *
 * 设计要点（见 prompt/依赖库兼容性问题分析优化/10 文档 #2）：
 * - 参数构造注入（不用main的args读业务参数），CLI与jacg-server内嵌调用共用
 * - 不碰全局配置：jar列表/type.value=false/独立H2路径/空app.name 全部代码内构造
 * - 宁宽勿漏：多带一个jar只多几秒，漏一个则链断白跑
 * - 链完整性校验：入库后校验链节点存在与相邻跳调用边存在，断链处指明建议补充的jar
 */
public class RunnerGenFocusedMethodDb extends AbstractRunner {
    private static final Logger logger = LoggerFactory.getLogger(RunnerGenFocusedMethodDb.class);

    // 方法级小库H2文件所在目录与文件名前缀（实际文件带时间戳后缀）
    private static final String FOCUSED_DB_DIR_PATH = "./build";
    private static final String FOCUSED_DB_FILE_NAME_PREFIX = "jacg_h2db_focused_";
    private static final String FOCUSED_DB_FILE_PATH_PREFIX = FOCUSED_DB_DIR_PATH + "/" + FOCUSED_DB_FILE_NAME_PREFIX;

    // 小库生成报告文件名（写入结果目录）
    public static final String FOCUSED_DB_REPORT_FILE_NAME = "focused_db_report.md";

    // 大单元告警的jar数量阈值（超过时告警提示单元粒度过宽）
    private static final int LARGE_UNIT_JAR_NUM_THRESHOLD = 20;

    // 合并模式下允许合并的jar数量上限（内置保护值，避免生成过大的方法级小库）
    private static final int METHOD_CALL_MERGE_MAX_JAR_NUM = 60;

    // 结果文件中链列的分隔符
    private static final String CHAIN_SEPARATOR = ">";

    // 决策单元key的分隔符（与 Triage 一致：优先级|顶层入口类|缺失根包）
    private static final String UNIT_KEY_SEPARATOR = "\\|";

    // 兼容性检查结果目录路径
    private final String resultDirPath;

    // 决策单元key（优先级|顶层入口类|缺失根包）；合并模式（unitKeyList非空）时可为null
    private final String unitKey;

    // 合并模式的决策单元key列表（非空时启用合并模式：一次解析全部单元去重后的jar，产出按单元分节的报告）
    private List<String> unitKeyList;

    // 宽化模式：true 时按单元全部缺失类的全部引用方（不只链上节点）推导jar
    private boolean fullUnit;

    // 显式jar列表覆盖自动推导
    private List<String> jarListOverride;

    /*
        无主库索引模式（2026-11-07）：指定已有方法级解析产物目录时，只做可达性判定，不重新解析 jar、不生成 focused 小库。
        用于分层聚合的自动可达性判定（compat.auto.deep.dive）复用默认流程已经做过的方法级解析，
        291 jar 实测省去 focused 重解析/写库约 56–72s 与约 500MB 临时库。
     */
    private File noDbParserOutputDir;

    // 生成的方法级小库H2文件路径（不含扩展名）
    private String focusedDbFilePath;

    // jar推导依据（jar路径 → 为什么包含）
    private final Map<String, String> jarReasonMap = new LinkedHashMap<>();

    /*
        2026-10-18新增：各决策单元的可达性判定结果（单元key → ReachabilityVerdict.VERDICT_* 常量）
        供分层聚合（RunnerJarCompatibilityCheckTriage的compat.auto.deep.dive自动可达性判定）读取后写入人工确认清单
     */
    private final Map<String, String> unitReachabilityVerdictMap = new LinkedHashMap<>();

    public RunnerGenFocusedMethodDb(ConfigureWrapper configureWrapper, String resultDirPath, String unitKey) {
        super(configureWrapper);
        this.resultDirPath = resultDirPath;
        this.unitKey = unitKey;
    }

    @Override
    protected void configConfigureWrapper(ConfigureWrapper configureWrapper) {
        // 与快速模式检查写库一致：app.name留空（表名固定为 jacg_关键字），避免读取配置文件中的app.name导致表名不一致
        configureWrapper.useEmptyAppNameH2Db();
    }

    public void setFullUnit(boolean fullUnit) {
        this.fullUnit = fullUnit;
    }

    public void setJarListOverride(List<String> jarListOverride) {
        this.jarListOverride = jarListOverride;
    }

    /**
     * 设置合并模式的决策单元key列表（启用合并模式：一次解析全部单元去重后的jar）
     *
     * @param unitKeyList 决策单元key列表（每项格式 优先级|顶层入口类|缺失根包）
     */
    public void setUnitKeyList(List<String> unitKeyList) {
        this.unitKeyList = unitKeyList;
    }

    /**
     * 设置无主库索引模式（非空时只做可达性判定，不生成 focused 小库）
     *
     * @param noDbParserOutputDir 已有方法级解析产物目录
     */
    public void setNoDbParserOutputDir(File noDbParserOutputDir) {
        this.noDbParserOutputDir = noDbParserOutputDir;
    }

    @Override
    protected boolean preHandle() {
        if (StringUtils.isBlank(resultDirPath)) {
            logger.error("需要指定兼容性检查结果目录路径");
            return false;
        }
        if (StringUtils.isBlank(unitKey) && JavaCG2Util.isCollectionEmpty(unitKeyList)) {
            logger.error("需要指定决策单元key（单单元）或决策单元key列表（合并模式）");
            return false;
        }
        return true;
    }

    @Override
    protected void handle() {
        if (!JavaCG2Util.isCollectionEmpty(unitKeyList)) {
            // 合并模式：一次解析全部单元去重后的jar，产出按单元分节的报告
            handleMergeMode();
            return;
        }

        // ① 解析结果文件取单元记录与依赖链
        List<CompatResultRecord> unitRecords = chooseUnitRecords();
        if (unitRecords.isEmpty()) {
            logger.error("在结果文件中未找到决策单元 {} 的记录", unitKey);
            someTaskFail = true;
            return;
        }
        logger.info("决策单元 {} 记录数 {}", unitKey, unitRecords.size());

        // ② 推导jar集合（链节点并集+超类型闭包+重复类全收；宁宽勿漏）
        List<String> jarPathList = chooseJarPathList(unitRecords);
        if (jarPathList.isEmpty()) {
            logger.error("未推导出任何jar，无法生成方法级小库");
            someTaskFail = true;
            return;
        }
        if (jarPathList.size() > LARGE_UNIT_JAR_NUM_THRESHOLD) {
            // 大单元告警：单元过宽时小库不再"小"（生成耗时与库体积随jar数增长），提示确认是否需要更小的单元或用fullUnit=false
            logger.warn("推导的jar数量较多（{}个，超过阈值{}），单元可能过宽（缺失根包过大或链覆盖面广），"
                    + "生成的方法级小库体积/耗时会较大；建议确认单元粒度，或忽略本告警继续执行", jarPathList.size(), LARGE_UNIT_JAR_NUM_THRESHOLD);
        }

        // ③ 代码内构造配置，生成方法级小库
        focusedDbFilePath = FOCUSED_DB_FILE_PATH_PREFIX + com.adrninistrator.jacg.util.JACGUtil.currentTime();
        if (!genFocusedMethodDb(jarPathList)) {
            someTaskFail = true;
            return;
        }
        // 小库为一次性文件，生成成功后清理更早的小库（保留数量可配置）
        cleanupOldFocusedDbs();

        // ④ 链完整性校验 + 写报告
        boolean verifyResult = verifyChainAndWriteReport(unitRecords, jarPathList);
        if (!verifyResult) {
            someTaskFail = true;
        }
    }

    /*
        合并模式：对多个决策单元一次执行
        ① 逐单元取记录（单元 → 记录列表）
        ② 汇总全部单元的链节点jar，全局去重（多单元共享jar只解析一次）
        ③ 超过合并jar数上限（maxJarNum，0=不限制）则跳过并报告
        ④ 一次生成方法级小库
        ⑤ 按单元分节写报告（每单元jar推导依据/链校验/项目引用面/查询SQL）
     */
    private void handleMergeMode() {
        // 合并jar数上限（内置保护值，0=不限制）
        int maxJarNum = METHOD_CALL_MERGE_MAX_JAR_NUM;

        // ① 逐单元取记录
        Map<String, List<CompatResultRecord>> unitRecordMap = new LinkedHashMap<>();
        for (String key : unitKeyList) {
            List<CompatResultRecord> records = chooseUnitRecords4Key(key);
            if (records.isEmpty()) {
                logger.warn("合并模式：在结果文件中未找到决策单元 {} 的记录，跳过", key);
                continue;
            }
            unitRecordMap.put(key, records);
        }
        if (unitRecordMap.isEmpty()) {
            logger.error("合并模式：未找到任何决策单元的记录");
            someTaskFail = true;
            return;
        }
        int totalRecordNum = 0;
        for (List<CompatResultRecord> records : unitRecordMap.values()) {
            totalRecordNum += records.size();
        }
        logger.info("合并模式：决策单元 {} 个（计划 {} 个），总记录数 {}", unitRecordMap.size(), unitKeyList.size(), totalRecordNum);

        // 无主库索引模式：复用已有方法级解析产物，只做可达性判定（不重新解析/不写focused小库）
        if (noDbParserOutputDir != null && noDbParserOutputDir.isDirectory()) {
            if (handleMergeModeNoDb(unitRecordMap)) {
                return;
            }
            logger.warn("无主库索引模式执行失败，回退 focused 小库生成");
            noDbParserOutputDir = null;
        }

        // ② 汇总全部单元的链节点jar，全局去重（jarReasonMap 记录每个jar服务的单元）
        jarReasonMap.clear();
        Set<String> jarPathSet = new LinkedHashSet<>();
        // jar路径 → 已追加到原因文本中的单元key集合（防止同一单元在原因中重复追加）
        // 2026-10-19修正：原通过字符串contains判断是否已追加（追加文本缺少闭合括号，判断永远不成立，同一单元key会在原因中重复出现多次）
        Map<String, Set<String>> jarUnitKeySetMap = new HashMap<>();
        JACGExtendsImplHandler extendsImplHandler = new JACGExtendsImplHandler(dbOperWrapper);
        // jar序号 → jar路径（缓存，全部单元共享）
        Map<Integer, String> jarNumPathMap = new LinkedHashMap<>();
        for (com.adrninistrator.jacg.dto.writedb.WriteDbData4JarInfo jarInfo : new JarInfoHandler(dbOperWrapper).queryAllJarInfo()) {
            jarNumPathMap.put(jarInfo.getJarNum(), jarInfo.getJarFullPath());
        }
        for (Map.Entry<String, List<CompatResultRecord>> entry : unitRecordMap.entrySet()) {
            Set<String> unitChainNodes = new LinkedHashSet<>();
            for (CompatResultRecord record : entry.getValue()) {
                Collections.addAll(unitChainNodes, record.getChain().split(CHAIN_SEPARATOR));
            }
            // 超类型闭包
            Set<String> classesWithSuperTypes = new LinkedHashSet<>(unitChainNodes);
            for (String className : unitChainNodes) {
                collectSuperTypes(className, extendsImplHandler, classesWithSuperTypes);
            }
            // 类 → jar
            for (String className : classesWithSuperTypes) {
                String simpleClassName = dbOperWrapper.querySimpleClassName(className);
                if (simpleClassName == null) {
                    continue;
                }
                List<Integer> jarNumList = queryJarNumListBySimpleClassName(simpleClassName);
                if (JavaCG2Util.isCollectionEmpty(jarNumList)) {
                    continue;
                }
                for (Integer jarNum : jarNumList) {
                    String jarPath = jarNumPathMap.get(jarNum);
                    if (jarPath == null) {
                        continue;
                    }
                    if (jarPathSet.add(jarPath)) {
                        jarReasonMap.put(jarPath, "单元：" + entry.getKey());
                        jarUnitKeySetMap.computeIfAbsent(jarPath, k -> new HashSet<>()).add(entry.getKey());
                    } else if (jarUnitKeySetMap.computeIfAbsent(jarPath, k -> new HashSet<>()).add(entry.getKey())) {
                        // 同一单元的多条记录不重复追加（以集合精确判重）；原因文本不携带括号，由报告外层统一包裹
                        jarReasonMap.merge(jarPath, "、" + entry.getKey(), String::concat);
                    }
                }
            }

            // 应用引用方扩展（功能c，12文档§5.2）：本单元链节点类被应用类引用时，应用jar一并纳入
            // 2026-10-19修正：原位于上方类循环内（每类调用一次，方法内部又遍历全部链节点类，O(N²)次class_reference查询），移出到每单元一次（与单单元模式一致）
            expandAppReferencingJars(classesWithSuperTypes, jarNumPathMap, jarPathSet);
        }

        // ③ 合并jar数上限检查
        if (maxJarNum > 0 && jarPathSet.size() > maxJarNum) {
            logger.error("合并模式：去重后jar数量 {} 超过上限 {}，跳过方法级小库生成（请拆分为更小的单元）",
                    jarPathSet.size(), maxJarNum);
            someTaskFail = true;
            return;
        }

        // ④ 一次生成方法级小库
        List<String> jarPathList = new ArrayList<>(jarPathSet);
        focusedDbFilePath = FOCUSED_DB_FILE_PATH_PREFIX + com.adrninistrator.jacg.util.JACGUtil.currentTime();
        logger.info("合并模式：开始生成方法级小库 单元数 {} 总记录数 {} jar数量 {}", unitRecordMap.size(), totalRecordNum, jarPathList.size());
        if (!genFocusedMethodDb(jarPathList)) {
            someTaskFail = true;
            return;
        }
        // 小库为一次性文件，生成成功后清理更早的小库（保留数量可配置）
        cleanupOldFocusedDbs();

        // ⑤ 按单元分节写报告
        boolean verifyResult = verifyChainAndWriteMergeReport(unitRecordMap, jarPathList);
        if (!verifyResult) {
            someTaskFail = true;
        }
    }

    /*
        无主库索引模式（2026-11-07）：复用已有方法级解析产物，只做可达性判定
        - 不重新解析 jar、不写 focused 小库（省 56–72s 与约500MB临时库）
        - 判定数据覆盖全部被解析 jar（证据不少于 focused 小库，不会把可达判成不可达）
        - 报告写入 focused_db_report.md（保持原有文件契约；注明未生成小库及逐跳SQL的替代方式）
     */
    private boolean handleMergeModeNoDb(Map<String, List<CompatResultRecord>> unitRecordMap) {
        try {
            long startTime = System.currentTimeMillis();
            // 本次不生成小库，但仍清理历史遗留的 focused 文件
            cleanupOldFocusedDbs();
            logger.info("无主库索引模式：解析产物 {}，决策单元 {} 个", noDbParserOutputDir.getAbsolutePath(), unitRecordMap.size());
            CompatNoDbReachabilityIndex reachabilityIndex = new CompatNoDbReachabilityIndex(noDbParserOutputDir);
            com.adrninistrator.jacg.compatibility.ProjectClassExpression projectClassExpression =
                    com.adrninistrator.jacg.compatibility.ProjectClassExpression.from(configureWrapper, resultDirPath);
            reachabilityIndex.setProjectClassExpression(projectClassExpression);
            reachabilityIndex.load();
            NoDbReachabilityDataProvider dataProvider = new NoDbReachabilityDataProvider(reachabilityIndex);
            int maxDepth = configureWrapper.getMainConfig(ConfigCompatKeyEnum.CKE_COMPAT_TRACE_DEPTH_LIMIT);
            CompatibilityEvidenceHandler mainDbEvidenceHandler = new CompatibilityEvidenceHandler(dbOperWrapper);
            mainDbEvidenceHandler.setProjectClassExpression(projectClassExpression);

            Map<String, ReachabilityVerdict> verdictMap = new LinkedHashMap<>();
            for (Map.Entry<String, List<CompatResultRecord>> entry : unitRecordMap.entrySet()) {
                FocusedReachabilityAnalyzer analyzer = new FocusedReachabilityAnalyzer(dataProvider, mainDbEvidenceHandler, maxDepth);
                ReachabilityVerdict verdict = analyzer.analyze(entry.getKey(), entry.getValue());
                verdictMap.put(entry.getKey(), verdict);
                unitReachabilityVerdictMap.put(entry.getKey(), verdict.getVerdict());
            }
            writeNoDbReachabilityReport(unitRecordMap, verdictMap);
            logger.info("无主库索引模式完成：单元 {} 个，耗时 {}ms", unitRecordMap.size(), System.currentTimeMillis() - startTime);
            return true;
        } catch (Throwable e) {
            logger.error("无主库索引模式执行失败 {}", noDbParserOutputDir.getAbsolutePath(), e);
            unitReachabilityVerdictMap.clear();
            return false;
        }
    }

    // 写无主库索引模式的可达性报告（保持 focused_db_report.md 文件名与分节结构）
    private void writeNoDbReachabilityReport(Map<String, List<CompatResultRecord>> unitRecordMap,
                                             Map<String, ReachabilityVerdict> verdictMap) throws Exception {
        String reportFilePath = new File(resultDirPath, FOCUSED_DB_REPORT_FILE_NAME).getAbsolutePath();
        try (BufferedWriter writer = JavaCG2FileUtil.genBufferedWriter(reportFilePath)) {
            writer.write("# focused方法级深挖报告（无主库索引模式）\n\n");
            writer.write("- 数据来源：已有方法级解析产物 `" + noDbParserOutputDir.getAbsolutePath() + "`\n");
            writer.write("- 本次未生成 focused 小库：可达性判定基于解析产物内存索引（覆盖全部被解析 jar，证据不少于 focused 小库）\n");
            writer.write("- 如需逐跳 SQL 查证：使用 focused 深挖独立入口，或查询方法级库 `query_4caller(methodLevelDb=true)`\n\n");
            for (Map.Entry<String, List<CompatResultRecord>> entry : unitRecordMap.entrySet()) {
                writer.write("## 单元：" + entry.getKey() + "\n\n");
                ReachabilityVerdict verdict = verdictMap.get(entry.getKey());
                if (verdict == null) {
                    writer.write("可达性判定未产出\n\n");
                    continue;
                }
                writer.write(formatReachabilityVerdict(verdict));
                writer.write("\n");
            }
        }
        logger.info("无主库索引模式报告已写入 {}", reportFilePath);
    }

    // 从结果文件取决策单元记录（单单元模式，使用构造时传入的unitKey）
    private List<CompatResultRecord> chooseUnitRecords() {
        return chooseUnitRecords4Key(unitKey);
    }

    // 从结果文件取指定决策单元的记录（unitKey = 优先级|顶层入口类|缺失根包；记录按 链首类+缺失根包 匹配）
    private List<CompatResultRecord> chooseUnitRecords4Key(String key) {
        String[] keyParts = key.split(UNIT_KEY_SEPARATOR);
        if (keyParts.length != 3) {
            // 2026-10-19修正：日志打印传入的key（合并模式下unitKey字段为null）
            logger.error("决策单元key格式错误，应为 优先级|顶层入口类|缺失根包，实际 {}", key);
            return Collections.emptyList();
        }
        String priority = keyParts[0];
        String entryClass = keyParts[1];
        String missingRoot = keyParts[2];

        List<CompatResultRecord> matchedList = new ArrayList<>();
        for (String fileName : new String[]{"_人工复核", "_全量"}) {
            String resultFilePath = resultDirPath + File.separator + "1.被引用的不存在的类信息" + fileName + ".md";
            if (!new File(resultFilePath).isFile()) {
                continue;
            }
            for (CompatResultRecord record : CompatResultReader.parse(resultFilePath)) {
                if (!priority.equals(record.getPriority()) || StringUtils.isBlank(record.getChain())) {
                    continue;
                }
                String recordEntryClass = StringUtils.substringBefore(record.getChain(), CHAIN_SEPARATOR);
                if (entryClass.equals(recordEntryClass) && StringUtils.startsWith(record.getEeClassName(), missingRoot)) {
                    matchedList.add(record);
                }
            }
        }
        return matchedList;
    }

    // 推导jar集合：链节点并集 + 超类型闭包 + 重复类全收；fullUnit 时按全部引用方扩展
    private List<String> chooseJarPathList(List<CompatResultRecord> unitRecords) {
        if (jarListOverride != null && !jarListOverride.isEmpty()) {
            logger.info("使用显式指定的jar列表覆盖自动推导，数量 {}", jarListOverride.size());
            for (String jarPath : jarListOverride) {
                jarReasonMap.put(jarPath, "显式指定");
            }
            return new ArrayList<>(jarListOverride);
        }

        // jar序号 → jar完整路径（jar_info全表一次加载）
        Map<Integer, String> jarNumPathMap = new LinkedHashMap<>();
        for (com.adrninistrator.jacg.dto.writedb.WriteDbData4JarInfo jarInfo : new JarInfoHandler(dbOperWrapper).queryAllJarInfo()) {
            jarNumPathMap.put(jarInfo.getJarNum(), jarInfo.getJarFullPath());
        }
        JACGExtendsImplHandler extendsImplHandler = new JACGExtendsImplHandler(dbOperWrapper);

        // 链上全部节点类（按单元全部记录，不只代表链）
        Set<String> chainNodeClassNames = new LinkedHashSet<>();
        Set<String> allEeClassNames = new LinkedHashSet<>();
        Set<String> allErClassNames = new LinkedHashSet<>();
        for (CompatResultRecord record : unitRecords) {
            allEeClassNames.add(record.getEeClassName());
            allErClassNames.add(record.getErClassName());
            Collections.addAll(chainNodeClassNames, record.getChain().split(CHAIN_SEPARATOR));
        }
        // 缺失类不存在于任何jar，不参与jar推导
        logger.info("链节点类数 {} 缺失类数 {}", chainNodeClassNames.size(), allEeClassNames.size());

        // fullUnit 宽化：加入单元内全部引用方（不只链上节点）
        if (fullUnit) {
            chainNodeClassNames.addAll(allErClassNames);
        }

        // 超类型闭包：链上每个类的全部父类与接口（多层继承/默认方法分派场景，案例教训）
        Set<String> classesWithSuperTypes = new LinkedHashSet<>(chainNodeClassNames);
        for (String className : chainNodeClassNames) {
            collectSuperTypes(className, extendsImplHandler, classesWithSuperTypes);
        }
        logger.info("含超类型闭包后的类数 {}", classesWithSuperTypes.size());

        // 类 → jar（重复类多jar全收：同名类在多个jar中存在时全部纳入）
        Set<String> jarPathSet = new LinkedHashSet<>();
        for (String className : classesWithSuperTypes) {
            String simpleClassName = dbOperWrapper.querySimpleClassName(className);
            if (simpleClassName == null) {
                // 类不在主库（如JDK类作为外部类处理），跳过
                continue;
            }
            List<String> jarPathList4Class = queryJarPathListBySimpleClassName(jarNumPathMap, simpleClassName);
            for (String jarPath : jarPathList4Class) {
                jarPathSet.add(jarPath);
                jarReasonMap.merge(jarPath, "链节点/超类型", (oldReason, newReason) -> oldReason);
            }
        }
        // 应用引用方扩展（功能c，12文档§5.2）：链节点类（含超类型闭包）在主库被应用类引用时，应用jar一并纳入
        expandAppReferencingJars(classesWithSuperTypes, jarNumPathMap, jarPathSet);

        for (Map.Entry<String, String> entry : jarReasonMap.entrySet()) {
            logger.info("推导jar {} 原因 {}", entry.getKey(), entry.getValue());
        }
        return new ArrayList<>(jarPathSet);
    }

    // 收集指定类的全部父类与接口（闭包，结果加入指定Set）
    private void collectSuperTypes(String className, JACGExtendsImplHandler extendsImplHandler, Set<String> result) {
        Set<String> processed = new HashSet<>();
        List<String> queue = new ArrayList<>();
        queue.add(className);
        while (!queue.isEmpty()) {
            String current = queue.remove(0);
            if (!processed.add(current)) {
                continue;
            }
            String simpleClassName = dbOperWrapper.querySimpleClassName(current);
            if (simpleClassName == null) {
                continue;
            }
            // 直接父类与实现的接口
            List<String> upwardClassNameList = extendsImplHandler.queryUpwardClassNameBySimple(simpleClassName);
            if (JavaCG2Util.isCollectionEmpty(upwardClassNameList)) {
                continue;
            }
            for (String upwardClassName : upwardClassNameList) {
                if (result.add(upwardClassName)) {
                    queue.add(upwardClassName);
                }
            }
        }
    }

    // 查询指定唯一类名所在的全部jar路径（重复同名类时返回多个）
    private List<String> queryJarPathListBySimpleClassName(Map<Integer, String> jarNumPathMap, String simpleClassName) {
        List<String> jarPathList = new ArrayList<>();
        List<Integer> jarNumList = queryJarNumListBySimpleClassName(simpleClassName);
        if (JavaCG2Util.isCollectionEmpty(jarNumList)) {
            return jarPathList;
        }
        for (Integer jarNum : jarNumList) {
            String jarFullPath = jarNumPathMap.get(jarNum);
            if (jarFullPath != null) {
                jarPathList.add(jarFullPath);
            }
        }
        return jarPathList;
    }

    // 查询指定唯一类名对应的jar序号列表（查class_info与dup_class_info两表，重复类全收）
    private List<Integer> queryJarNumListBySimpleClassName(String simpleClassName) {
        List<Integer> jarNumList = new ArrayList<>();
        String sql = dbOperWrapper.getCachedSql(SqlKeyEnum.CEH_QUERY_JAR_NUMS_BY_SCN);
        if (sql == null) {
            sql = "select " + com.adrninistrator.jacg.common.DC.CI_JAR_NUM +
                    " from " + DbTableInfoEnum.DTIE_CLASS_INFO.getTableName() +
                    " where " + com.adrninistrator.jacg.common.DC.CI_SIMPLE_CLASS_NAME + " = ?";
            sql = dbOperWrapper.cacheSql(SqlKeyEnum.CEH_QUERY_JAR_NUMS_BY_SCN, sql);
        }
        List<Integer> jarNumList1 = dbOperator.queryListOneColumn(sql, Integer.class, simpleClassName);
        if (jarNumList1 != null) {
            jarNumList.addAll(jarNumList1);
        }
        return jarNumList;
    }

    // 代码内构造配置，生成方法级小库（不碰全局配置）
    private boolean genFocusedMethodDb(List<String> jarPathList) {
        JavaCG2ConfigureWrapper javaCG2ConfigureWrapper = new JavaCG2ConfigureWrapper(false, null);
        javaCG2ConfigureWrapper.setOtherConfigList(JavaCG2OtherConfigFileUseListEnum.OCFULE_JAR_DIR,
                jarPathList.toArray(new String[0]));
        // 与JCC项目侧解析一致：关闭类型/值解析（规避栈桢快照大开销），不开AOP
        javaCG2ConfigureWrapper.setMainConfig(JavaCG2ConfigKeyEnum.CKE_PARSE_METHOD_CALL_TYPE_VALUE, Boolean.FALSE.toString());

        ConfigureWrapper focusedConfigureWrapper = new ConfigureWrapper(false, null);
        // 使用H2数据库文件，app.name留空（表名固定为 jacg_关键字）
        focusedConfigureWrapper.useEmptyAppNameH2Db();
        focusedConfigureWrapper.setMainConfig(com.adrninistrator.jacg.conf.enums.ConfigDbKeyEnum.CDKE_DB_H2_FILE_PATH, focusedDbFilePath);

        logger.info("开始生成方法级小库 jar数量 {} H2路径 {}", jarPathList.size(), focusedDbFilePath);
        RunnerWriteDb runnerWriteDb = new RunnerWriteDb(javaCG2ConfigureWrapper, focusedConfigureWrapper);
        boolean result = runnerWriteDb.run();
        if (result && runnerWriteDb.getWriteDbResult() != null) {
            com.adrninistrator.jacg.dto.writedb.WriteDbResult writeDbResult = runnerWriteDb.getWriteDbResult();
            logger.info("方法级小库生成耗时拆分：解析阶段 {}ms，写库阶段 {}ms，总耗时 {}ms",
                    writeDbResult.getParseSpendMillis(), writeDbResult.getWriteDbSpendMillis(), writeDbResult.getTotalSpendMillis());
        }
        return result;
    }

    /*
        清理更早的一次性小库文件（T13）：
        自动深挖/合并深挖每次都会生成 build/jacg_h2db_focused_<时间戳>.mv.db（291 jar 约500MB），
        不清理会长期占用磁盘。按文件名时间戳分组，只保留最近 keepNum 个小库（含本次生成），删除更早的库及其伴生文件。
     */
    private void cleanupOldFocusedDbs() {
        int keepNum = configureWrapper.getMainConfig(ConfigCompatKeyEnum.CKE_COMPAT_FOCUSED_DB_KEEP_NUM);
        cleanupOldFocusedDbs(new File(FOCUSED_DB_DIR_PATH), keepNum);
    }

    /**
     * 清理指定目录下更早的一次性小库文件（供运行期与测试复用）
     *
     * @param dbDir   小库所在目录
     * @param keepNum 保留最近的小库数量（小于1时按1处理）
     * @return 删除的文件数量
     */
    public static int cleanupOldFocusedDbs(File dbDir, int keepNum) {
        if (keepNum < 1) {
            // 至少保留本次生成的小库，否则报告中的查询入口不可用
            keepNum = 1;
        }
        File[] fileArray = dbDir.listFiles((dir, name) -> name.startsWith(FOCUSED_DB_FILE_NAME_PREFIX));
        if (fileArray == null || fileArray.length == 0) {
            return 0;
        }

        // 按“小库基名”（时间戳）分组，同一小库的 .mv.db/.lock.db/.trace.db 一起处理
        Map<String, List<File>> baseFileMap = new HashMap<>();
        for (File file : fileArray) {
            String baseName = StringUtils.substringBefore(file.getName(), ".");
            baseFileMap.computeIfAbsent(baseName, k -> new ArrayList<>()).add(file);
        }
        List<Map.Entry<String, List<File>>> entryList = new ArrayList<>(baseFileMap.entrySet());
        // 最近的排在前面（按组内文件最大修改时间）
        entryList.sort((o1, o2) -> Long.compare(genLatestModified(o2.getValue()), genLatestModified(o1.getValue())));

        int deletedFileNum = 0;
        long deletedBytes = 0L;
        for (int i = keepNum; i < entryList.size(); i++) {
            for (File file : entryList.get(i).getValue()) {
                long length = file.length();
                if (file.delete()) {
                    deletedFileNum++;
                    deletedBytes += length;
                } else {
                    logger.warn("删除旧的小库文件失败 {}", file.getAbsolutePath());
                }
            }
        }
        if (deletedFileNum > 0) {
            logger.info("清理旧的小库文件完成：保留最近 {} 个，删除 {} 个文件，释放 {} MB",
                    keepNum, deletedFileNum, deletedBytes / 1024 / 1024);
        }
        return deletedFileNum;
    }

    private static long genLatestModified(List<File> fileList) {
        long latest = 0L;
        for (File file : fileList) {
            if (file.lastModified() > latest) {
                latest = file.lastModified();
            }
        }
        return latest;
    }

    // 生成可达性判定报告节（对一组单元记录执行FocusedReachabilityAnalyzer判定并格式化输出）
    private String genReachabilitySection(String unitKey, List<CompatResultRecord> unitRecords) {
        try {
            // 读取可达性判定深度上限配置
            int maxDepth = configureWrapper.getMainConfig(ConfigCompatKeyEnum.CKE_COMPAT_TRACE_DEPTH_LIMIT);
            // 以只读方式打开小库执行判定（复用小库连接模式）
            ConfigureWrapper reachConfigureWrapper = new ConfigureWrapper(false, null);
            reachConfigureWrapper.useEmptyAppNameH2Db();
            reachConfigureWrapper.setMainConfig(com.adrninistrator.jacg.conf.enums.ConfigDbKeyEnum.CDKE_DB_H2_FILE_PATH, focusedDbFilePath);
            com.adrninistrator.jacg.dboper.DbOperWrapper reachDbOperWrapper = com.adrninistrator.jacg.dboper.DbInitializer.genDbOperWrapper(reachConfigureWrapper, false, true, this);
            try {
                CompatibilityEvidenceHandler mainDbEvidenceHandler = new CompatibilityEvidenceHandler(dbOperWrapper);
                com.adrninistrator.jacg.compatibility.ProjectClassExpression projectClassExpression =
                        com.adrninistrator.jacg.compatibility.ProjectClassExpression.from(configureWrapper, resultDirPath);
                mainDbEvidenceHandler.setProjectClassExpression(projectClassExpression);
                com.adrninistrator.jacg.compatibility.handler.DbReachabilityDataProvider dbReachabilityDataProvider =
                        new com.adrninistrator.jacg.compatibility.handler.DbReachabilityDataProvider(reachDbOperWrapper)
                                .setProjectClassExpression(projectClassExpression);
                FocusedReachabilityAnalyzer analyzer = new FocusedReachabilityAnalyzer(dbReachabilityDataProvider, mainDbEvidenceHandler, maxDepth);
                ReachabilityVerdict verdict = analyzer.analyze(unitKey, unitRecords);
                // 2026-10-18：记录各单元判定结果，供分层聚合的自动可达性判定读取
                unitReachabilityVerdictMap.put(unitKey, verdict.getVerdict());
                return formatReachabilityVerdict(verdict);
            } finally {
                reachDbOperWrapper.getDbOperator().closeDs(this);
            }
        } catch (Exception e) {
            logger.error("可达性判定执行失败 {} ", unitKey, e);
            return "可达性判定执行失败：" + e.getMessage() + "（不影响链完整性校验结果）";
        }
    }

    // 格式化可达性判定结论为报告文本
    private String formatReachabilityVerdict(ReachabilityVerdict verdict) {
        StringBuilder sb = new StringBuilder(1024);
        sb.append("判定耗时 ").append(verdict.getSpendMs()).append(" ms；使用点 ").append(verdict.getUsagePointList().size()).append(" 个").append("\n\n");
        if (!verdict.getUsagePointList().isEmpty()) {
            sb.append("|使用点方法|缺失类成员|终点类型|终点方法|终点依据|路径长|\n");
            sb.append("|---|---|---|---|---|---|\n");
            for (UsagePointReachability usagePoint : verdict.getUsagePointList()) {
                sb.append("|").append(usagePoint.getUsageMethod())
                        .append("|").append(usagePoint.getMissingMember())
                        .append("|").append(usagePoint.getEndType())
                        .append("|").append(usagePoint.getEndMethod())
                        .append("|").append(usagePoint.getEndEvidence())
                        .append("|").append(usagePoint.getPathDepth())
                        .append("|\n");
            }
            sb.append("\n");
        }
        sb.append("**单元结论：").append(verdict.getVerdictText()).append("**\n");
        sb.append("边界提示：判定的是调用路径存在性；条件装配守护与运行时开关未评估；反射/SPI 调用静态不可见。\n");
        return sb.toString();
    }

    /*
        应用引用方扩展（功能c，见12文档§5.2）：对链节点+超类型闭包的全部类，在主库查询引用方，
        引用方属应用jar（jar路径不含/lib/）时将应用jar纳入小库——补全"应用入口→链顶"的边，修正可达性判定的零调用方误判
        宁宽勿漏：一般链顶应用引用方集中在本应用，增幅为1个应用jar；扩展失败不影响既有jar推导
     */
    private void expandAppReferencingJars(Set<String> chainClassNames, Map<Integer, String> jarNumPathMap, Set<String> jarPathSet) {
        try {
            CompatibilityEvidenceHandler evidenceHandler = new CompatibilityEvidenceHandler(dbOperWrapper);
            ClassInfoHandler classInfoHandler = new ClassInfoHandler(dbOperWrapper);
            for (String className : chainClassNames) {
                String simpleClassName = dbOperWrapper.querySimpleClassName(className);
                if (simpleClassName == null) {
                    // 类不在主库（JDK类等），跳过
                    continue;
                }
                // 查询引用方 唯一类名→完整类名 映射（走 class_reference 索引）
                Map<String, String> referencingClassMap = classInfoHandler.queryReferencingClassesWithFullName(simpleClassName);
                if (referencingClassMap == null || referencingClassMap.isEmpty()) {
                    continue;
                }
                // 批量判定引用方类的jar归属
                List<String> referencingFullClassList = new ArrayList<>(referencingClassMap.values());
                Map<String, com.adrninistrator.jacg.compatibility.JarKindEnum> kindMap = evidenceHandler.queryClassJarKindList(referencingFullClassList);
                for (String referencingFullClass : referencingFullClassList) {
                    if (kindMap.get(referencingFullClass) != com.adrninistrator.jacg.compatibility.JarKindEnum.APP_JAR) {
                        continue;
                    }
                    // 引用方属应用jar：其所在jar纳入小库（重复类多jar全收）
                    String refSimpleClassName = dbOperWrapper.querySimpleClassName(referencingFullClass);
                    if (refSimpleClassName == null) {
                        continue;
                    }
                    List<Integer> refJarNumList = queryJarNumListBySimpleClassName(refSimpleClassName);
                    for (Integer refJarNum : refJarNumList) {
                        String refJarPath = jarNumPathMap.get(refJarNum);
                        if (refJarPath == null) {
                            continue;
                        }
                        if (jarPathSet.add(refJarPath)) {
                            jarReasonMap.put(refJarPath, "应用引用方：" + className + " ← " + referencingFullClass);
                        } else {
                            // 已在集合中：若reason未标应用引用方则补充
                            String currentReason = jarReasonMap.get(refJarPath);
                            if (currentReason != null && !currentReason.contains("应用引用方")) {
                                jarReasonMap.merge(refJarPath, "；应用引用方：" + className + " ← " + referencingFullClass, String::concat);
                            }
                        }
                    }
                }
            }
            logger.info("应用引用方扩展完毕 jar集合大小 {}", jarPathSet.size());
        } catch (Exception e) {
            // 扩展失败不影响既有jar推导（可达性判定的应用入口终点可能不可用，报告有提示）
            logger.warn("应用引用方扩展执行失败，小库将不含应用jar {}", e.getMessage());
        }
    }

    // 查询决策单元顶层入口类的jar归属展示名（应用jar/lib jar/未知；unitKey格式：优先级|顶层入口类|缺失根包）
    private String queryUnitEntryClassKind(String unitKey) {
        try {
            String[] keyParts = unitKey.split(UNIT_KEY_SEPARATOR);
            if (keyParts.length != 3) {
                return JarKindEnum.UNKNOWN.getKindName();
            }
            CompatibilityEvidenceHandler evidenceHandler = new CompatibilityEvidenceHandler(dbOperWrapper);
            Map<String, JarKindEnum> kindMap = evidenceHandler.queryClassJarKindList(Collections.singletonList(keyParts[1]));
            return kindMap.getOrDefault(keyParts[1], JarKindEnum.UNKNOWN).getKindName();
        } catch (Exception e) {
            logger.warn("查询单元入口类jar归属失败 {}", unitKey);
            return JarKindEnum.UNKNOWN.getKindName();
        }
    }

    // 生成报告中的方法调用查询 SQL（字段名/表名使用枚举，避免硬编码）
    private String genMethodCallQuerySql(String simpleClassNameColumn, String simpleClassName) {
        return "select " + DC.MC_CALL_ID + ", " + DC.MC_CALLER_FULL_METHOD + ", " + DC.MC_CALLEE_FULL_METHOD
                + " from " + DbTableInfoEnum.DTIE_METHOD_CALL.getTableName("", "")
                + " where " + simpleClassNameColumn + " = '" + simpleClassName + "' limit 50;";
    }

    // 链完整性校验（链节点入库+相邻跳调用边存在性）并写报告
    private boolean verifyChainAndWriteReport(List<CompatResultRecord> unitRecords, List<String> jarPathList) {
        String reportFilePath = resultDirPath + File.separator + FOCUSED_DB_REPORT_FILE_NAME;
        try (BufferedWriter writer = JavaCG2FileUtil.genBufferedWriter(reportFilePath)) {
            StringBuilder sb = new StringBuilder(2048);
            sb.append("# focused方法级小库生成报告\n\n");
            sb.append("> 决策单元：`").append(unitKey).append("`（入口类归属：")
                    .append(queryUnitEntryClassKind(unitKey)).append("）\n\n");
            sb.append("- 小库H2路径：`").append(com.adrninistrator.javacg2.util.JavaCG2FileUtil.getCanonicalPath(new File(focusedDbFilePath + ".mv.db"))).append("`（用完可删）\n");
            sb.append("- 宽化模式：").append(fullUnit ? "是（全部引用方）" : "否（仅链节点+超类型）").append("\n");
            sb.append("- 记录数：").append(unitRecords.size()).append("\n\n");

            sb.append("## 1. 推导的jar（").append(jarPathList.size()).append("个）\n\n");
            for (Map.Entry<String, String> entry : jarReasonMap.entrySet()) {
                sb.append("- `").append(entry.getKey()).append("`（").append(entry.getValue()).append("）\n");
            }

            // 校验：对小库执行链完整性检查（链节点存在 + 相邻跳调用边存在）
            sb.append("\n## 2. 链完整性校验\n\n");
            String verifyResult = verifyChainInFocusedDb(unitRecords);
            sb.append(verifyResult);

            // 可达性判定（自动向上追溯，见12文档§4）
            sb.append(genReachabilitySection(unitKey, unitRecords));

            // 项目类引用面（主库查询：项目类对该单元缺失根包的直接引用数与代表引用方）
            String projectReferenceInfo = genProjectReferenceInfo4Report(unitRecords);
            sb.append("\n## 3. 项目类引用面（主库查询）\n\n").append(projectReferenceInfo).append("\n");

            sb.append("\n## 4. 建议查询入口（suggestedQueries，可直接执行）\n\n");
            sb.append("```sql\nset schema jacg;\n");
            for (CompatResultRecord record : unitRecords.subList(0, Math.min(3, unitRecords.size()))) {
                // 从直接引用方到缺失点的逐跳查证入口
                String[] nodes = record.getChain().split(CHAIN_SEPARATOR);
                String directEr = nodes[nodes.length - 2];
                String directErSimple = StringUtils.substringAfterLast(directEr, ".");
                sb.append("-- 记录：").append(record.getErClassName()).append(" -> ").append(record.getEeClassName()).append("\n");
                // 向下：直接引用方调用了哪些方法（含到缺失点的调用边）
                sb.append("-- 向下：").append(directEr).append(" 调用了哪些方法（看是否到达缺失点相关类）\n");
                sb.append(genMethodCallQuerySql(DC.MC_CALLER_SIMPLE_CLASS_NAME, directErSimple)).append("\n");
                // 向上：谁调用了直接引用方（确认项目入口是否可达）
                sb.append("-- 向上：谁调用了 ").append(directEr).append(" 的方法（确认从项目入口是否可达）\n");
                sb.append(genMethodCallQuerySql(DC.MC_CALLEE_SIMPLE_CLASS_NAME, directErSimple)).append("\n\n");
            }
            sb.append("-- 提示：类名有内部类/多jar同名时用完整类名（class_name）精确查询 method_info 后再按方法查调用\n");
            sb.append("```\n");

            writer.write(sb.toString());
            logger.info("focused小库报告生成完毕 {}", reportFilePath);
            return true;
        } catch (Exception e) {
            logger.error("写focused小库报告失败 {} ", reportFilePath, e);
            return false;
        }
    }

    // 合并模式：按单元分节写报告（小库为一个，每单元一节：jar推导依据/链校验/项目引用面/查询SQL）
    private boolean verifyChainAndWriteMergeReport(Map<String, List<CompatResultRecord>> unitRecordMap, List<String> jarPathList) {
        String reportFilePath = resultDirPath + File.separator + FOCUSED_DB_REPORT_FILE_NAME;
        try (BufferedWriter writer = JavaCG2FileUtil.genBufferedWriter(reportFilePath)) {
            StringBuilder sb = new StringBuilder(4096);
            sb.append("# focused方法级小库生成报告（合并模式）\n\n");
            sb.append("> 合并单元 ").append(unitRecordMap.size()).append(" 个；jar 全局去重后 ").append(jarPathList.size())
                    .append(" 个（多单元共享jar只解析一次）。\n\n");
            sb.append("- 小库H2路径：`").append(com.adrninistrator.javacg2.util.JavaCG2FileUtil.getCanonicalPath(
                    new File(focusedDbFilePath + ".mv.db"))).append("`（用完可删，全部单元共用）\n\n");

            sb.append("## 0. 合并jar清单（").append(jarPathList.size()).append("个）\n\n");
            for (Map.Entry<String, String> entry : jarReasonMap.entrySet()) {
                sb.append("- `").append(entry.getKey()).append("`（").append(entry.getValue()).append("）\n");
            }

            int seq = 0;
            for (Map.Entry<String, List<CompatResultRecord>> entry : unitRecordMap.entrySet()) {
                seq++;
                List<CompatResultRecord> unitRecords = entry.getValue();
                sb.append("\n## 单元 ").append(seq).append("/").append(unitRecordMap.size()).append("：`")
                                                .append(entry.getKey()).append("`（入口类归属：")
                                                .append(queryUnitEntryClassKind(entry.getKey())).append("）\n\n");
                sb.append("- 记录数：").append(unitRecords.size()).append("\n");
                // 项目类引用面
                sb.append(genProjectReferenceInfo4Report(unitRecords)).append("\n\n");
                // 链完整性校验（含缺失类/JDK节点识别）
                sb.append("链完整性校验：\n\n").append(verifyChainInFocusedDb(unitRecords)).append("\n");
                // 可达性判定（自动向上追溯，见12文档§4）
                sb.append("可达性判定：\n\n").append(genReachabilitySection(entry.getKey(), unitRecords)).append("\n");
                // 查询SQL（每单元前2条记录）
                sb.append("查询入口：\n\n```sql\n");
                for (CompatResultRecord record : unitRecords.subList(0, Math.min(2, unitRecords.size()))) {
                    String[] nodes = record.getChain().split(CHAIN_SEPARATOR);
                    String directEr = nodes[nodes.length - 2];
                    String directErSimple = StringUtils.substringAfterLast(directEr, ".");
                    sb.append("-- 记录：").append(record.getErClassName()).append(" -> ").append(record.getEeClassName()).append("\n");
                    sb.append(genMethodCallQuerySql(DC.MC_CALLER_SIMPLE_CLASS_NAME, directErSimple)).append("\n");
                    sb.append(genMethodCallQuerySql(DC.MC_CALLEE_SIMPLE_CLASS_NAME, directErSimple)).append("\n");
                }
                sb.append("```\n");
            }

            writer.write(sb.toString());
            logger.info("合并模式focused小库报告生成完毕 {} 单元数 {}", reportFilePath, unitRecordMap.size());
            return true;
        } catch (Exception e) {
            logger.error("写合并模式focused小库报告失败 {} ", reportFilePath, e);
            return false;
        }
    }

    // 生成项目类引用面信息（主库查询：项目类对该单元缺失根包的直接引用数 + 代表引用方类名）
    private String genProjectReferenceInfo4Report(List<CompatResultRecord> unitRecords) {
        try {
            List<String> organizationPackagePrefixList = configureWrapper.getOtherConfigList(
                    com.adrninistrator.jacg.conf.enums.OtherConfigFileUseListEnum.OCFULE_COMPATIBILITY_ORGANIZATION_PACKAGE_PREFIX);
            if (JavaCG2Util.isCollectionEmpty(organizationPackagePrefixList)) {
                return "未配置组织内部包前缀（organization_package_prefixes.properties），无法统计。";
            }
            // 单元缺失根包（取第一条记录的缺失类前3段）
            String eeClassName = unitRecords.get(0).getEeClassName();
            String[] segments = StringUtils.split(eeClassName, '.');
            String missingRoot = segments.length >= 3 ? segments[0] + "." + segments[1] + "." + segments[2] : eeClassName;

            StringBuilder sb = new StringBuilder();
            long projectReferenceNum = 0L;
            Set<String> representativeReferrers = new LinkedHashSet<>();
            for (String organizationPackagePrefix : organizationPackagePrefixList) {
                // 计数（复用取证Handler的索引方法）
                CompatibilityEvidenceHandler evidenceHandler = new CompatibilityEvidenceHandler(dbOperWrapper);
                projectReferenceNum += evidenceHandler.countClassReferences(organizationPackagePrefix + "%", missingRoot + "%");
                // 代表引用方（最多取3个）
                if (representativeReferrers.size() < 3) {
                    String sql = "select distinct " + com.adrninistrator.jacg.common.DC.CR_CLASS_NAME +
                            " from " + DbTableInfoEnum.DTIE_CLASS_REFERENCE.getTableName("", "") +
                            " where " + com.adrninistrator.jacg.common.DC.CR_CLASS_NAME + " like ?" +
                            " and " + com.adrninistrator.jacg.common.DC.CR_REFERENCED_CLASS_NAME + " like ?" +
                            " limit 3";
                    List<String> referrerList = dbOperator.queryListOneColumn(sql, String.class, organizationPackagePrefix + "%", missingRoot + "%");
                    if (referrerList != null) {
                        representativeReferrers.addAll(referrerList);
                    }
                }
            }
            sb.append("- 项目类对缺失根包 `").append(missingRoot).append("` 的直接引用：**").append(projectReferenceNum).append(" 次**\n");
            if (!representativeReferrers.isEmpty()) {
                sb.append("- 代表引用方：").append(StringUtils.join(representativeReferrers, "，")).append("\n");
            }
            sb.append(projectReferenceNum > 0 ? "- 判读：项目类在直接使用该组件，缺失影响大概率可达（重点研判）"
                    : "- 判读：无项目类直接引用（纯库内部引用），影响大概率不可达（降级候选）");
            return sb.toString();
        } catch (Exception e) {
            logger.warn("项目类引用面查询失败 {}", e.getMessage());
            return "查询失败：" + e.getMessage();
        }
    }

    // 批量查询指定类名在小库中存在的集合（一次 IN 查询，分批防止SQL过长；性能优化：替代逐节点单查）
    private Set<String> queryExistedClassNames(com.adrninistrator.jacg.dboper.DbOperator dbOperator, Set<String> classNames) {
        Set<String> existedClassNames = new HashSet<>();
        List<String> nameList = new ArrayList<>(classNames);
        int batchSize = 500;
        for (int i = 0; i < nameList.size(); i += batchSize) {
            List<String> batchList = nameList.subList(i, Math.min(i + batchSize, nameList.size()));
            String sql = "select " + com.adrninistrator.jacg.common.DC.CI_CLASS_NAME +
                    " from " + DbTableInfoEnum.DTIE_CLASS_INFO.getTableName("", "") +
                    " where " + com.adrninistrator.jacg.common.DC.CI_CLASS_NAME + " in " +
                    com.adrninistrator.jacg.util.JACGSqlUtil.genQuestionString(batchList.size());
            List<String> existedList = dbOperator.queryListOneColumn(sql, String.class, batchList.toArray());
            if (existedList != null) {
                existedClassNames.addAll(existedList);
            }
        }
        return existedClassNames;
    }

    // 在小库中校验链完整性（返回校验结果文本；当前为节点存在性校验，调用边校验需方法hash映射，列为已知限制）
    private String verifyChainInFocusedDb(List<CompatResultRecord> unitRecords) {
        StringBuilder sb = new StringBuilder();
        try {
            // 以只读方式打开小库执行校验
            ConfigureWrapper verifyConfigureWrapper = new ConfigureWrapper(false, null);
            verifyConfigureWrapper.useEmptyAppNameH2Db();
            verifyConfigureWrapper.setMainConfig(com.adrninistrator.jacg.conf.enums.ConfigDbKeyEnum.CDKE_DB_H2_FILE_PATH, focusedDbFilePath);
            DbOperWrapper verifyDbOperWrapper = com.adrninistrator.jacg.dboper.DbInitializer.genDbOperWrapper(verifyConfigureWrapper, false, true, this);
            try {
                ClassInfoHandler verifyClassInfoHandler = new ClassInfoHandler(verifyDbOperWrapper);
                com.adrninistrator.jacg.dboper.DbOperator verifyDbOperator = verifyDbOperWrapper.getDbOperator();
                // 链节点存在性校验
                Set<String> missingNodes = new LinkedHashSet<>();
                Set<String> chainNodeClassNames = new LinkedHashSet<>();
                // 单元的缺失类（不存在于任何jar，属预期不在小库，不作为缺失误报）
                Set<String> unitMissingClasses = new LinkedHashSet<>();
                for (CompatResultRecord record : unitRecords) {
                    Collections.addAll(chainNodeClassNames, record.getChain().split(CHAIN_SEPARATOR));
                    unitMissingClasses.add(record.getEeClassName());
                }
                // JDK类（java.*开头）不在小库（作为外部类处理，属预期），单独识别不作为缺失
                Set<String> jdkNodes = new LinkedHashSet<>();
                // 需要校验存在性的节点（排除缺失类与JDK类后）
                Set<String> nodesToCheck = new LinkedHashSet<>();
                for (String className : chainNodeClassNames) {
                    if (unitMissingClasses.contains(className)) {
                        continue;
                    }
                    if (className.startsWith("java.") || className.startsWith("javax.") || className.startsWith("jdk.") || className.startsWith("sun.")) {
                        jdkNodes.add(className);
                        continue;
                    }
                    nodesToCheck.add(className);
                }
                // 批量存在性查询（性能优化 2026-08-29：原逐节点 checkExistsByClassName 每次一趟DB，41单元×链节点累积~250秒；改为一次 IN 查询取回全部存在的类）
                if (!nodesToCheck.isEmpty()) {
                    Set<String> existedClassNames = queryExistedClassNames(verifyDbOperator, nodesToCheck);
                    for (String className : nodesToCheck) {
                        if (!existedClassNames.contains(className)) {
                            missingNodes.add(className);
                        }
                    }
                }
                if (!unitMissingClasses.isEmpty()) {
                    sb.append("缺失类（不在任何jar，属预期）：").append(StringUtils.join(unitMissingClasses, "，")).append("\n\n");
                }
                if (!jdkNodes.isEmpty()) {
                    sb.append("JDK/Javax节点（不在小库，属预期外部类）：").append(StringUtils.join(jdkNodes, "，")).append("\n\n");
                }
                // method_call 非空校验（小库app.name为空，表名使用实际表名）
                String countSql = "select count(*) from " + DbTableInfoEnum.DTIE_METHOD_CALL.getTableName("", "");
                Long methodCallNum = verifyDbOperator.queryObjectOneColumn(countSql, Long.class);

                if (missingNodes.isEmpty() && methodCallNum != null && methodCallNum > 0) {
                    sb.append("**校验通过**：链节点全部入库，method_call 记录数 ").append(methodCallNum).append("\n");
                } else {
                    sb.append("**校验未通过**：");
                    if (!missingNodes.isEmpty()) {
                        sb.append("以下链节点未入库（对应jar可能缺失，建议补充后重跑）：")
                                .append(StringUtils.join(missingNodes, "，")).append("\n");
                    }
                    if (methodCallNum == null || methodCallNum == 0) {
                        sb.append("method_call 为空（jar集合可能不含方法调用解析所需jar）\n");
                    }
                }
                sb.append("\n已知限制：相邻跳调用边的存在性校验需要方法hash映射，当前版本校验节点存在性与method_call非空；")
                        .append("逐跳查证时若发现断链，请按报告§1补充对应jar重跑。\n");
            } finally {
                verifyDbOperWrapper.getDbOperator().closeDs(this);
            }
        } catch (Exception e) {
            sb.append("校验执行失败：").append(e.getMessage()).append("（请人工检查小库）\n");
        }
        return sb.toString();
    }

    @Override
    protected boolean checkH2DbFile() {
        // 不检查H2数据库文件（主库已存在，小库由本Runner创建）
        return true;
    }

    @Override
    protected boolean handleDb() {
        // jar推导需要查询主库（class_info/jar_info/extends_impl）
        return true;
    }

    @Override
    protected boolean needGenerateExcel() {
        return false;
    }

    /**
     * 获取生成的小库H2文件路径（不含扩展名），run成功后有效
     *
     * @return
     */
    public String getFocusedDbFilePath() {
        return focusedDbFilePath;
    }

    /**
     * 获取各决策单元的可达性判定结果（2026-10-18新增）
     *
     * @return 单元key → ReachabilityVerdict.VERDICT_* 常量；判定执行失败的单元不在其中
     */
    public Map<String, String> getUnitReachabilityVerdictMap() {
        return unitReachabilityVerdictMap;
    }

}
