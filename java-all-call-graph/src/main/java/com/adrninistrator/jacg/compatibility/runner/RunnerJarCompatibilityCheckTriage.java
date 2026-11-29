package com.adrninistrator.jacg.compatibility.runner;


import com.adrninistrator.jacg.common.JACGConstants;
import com.adrninistrator.jacg.compatibility.AnnotationVisibilityResolver;
import com.adrninistrator.jacg.compatibility.CompatibilityBaselineIndex;
import com.adrninistrator.jacg.compatibility.CompatibilityClassUtil;
import com.adrninistrator.jacg.compatibility.CompatibilityDeclarationScanner;
import com.adrninistrator.jacg.compatibility.CompatibilityPriorityEnum;
import com.adrninistrator.jacg.compatibility.ComponentAttributionUtil;
import com.adrninistrator.jacg.compatibility.JarKindEnum;
import com.adrninistrator.jacg.compatibility.NoiseCategoryEnum;
import com.adrninistrator.jacg.compatibility.handler.CompatClassDataProvider;
import com.adrninistrator.jacg.compatibility.handler.DbCompatClassDataProvider;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.conf.enums.ConfigCompatKeyEnum;
import com.adrninistrator.jacg.conf.enums.OtherConfigFileUseListEnum;
import com.adrninistrator.jacg.runner.base.AbstractRunner;
import com.adrninistrator.jacg.writer.WriterSupportHeader;
import com.adrninistrator.javacg2.common.JavaCG2Constants;
import com.adrninistrator.javacg2.common.enums.ClassReferencePositionEnum;
import com.adrninistrator.javacg2.util.JavaCG2FileUtil;
import com.adrninistrator.javacg2.util.JavaCG2Util;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.BufferedWriter;
import java.io.File;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.Comparator;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * @author adrninistrator
 * @date 2026/8/8
 * @description: Jar兼容性检查结果分层聚合入口类
 * 对 RunnerJarCompatibilityCheckFast 生成的结果文件（不依赖数据库）做二次聚合：
 * 1. 分层统计：各优先级 总记录数/链非空/链空/@ConditionalOnClass/去重缺失类数
 * 2. 决策单元：链非空记录按（顶层入口项目类 × 缺失类根包）聚合，"记录数 → 决策数"
 * 3. 链空记录按缺失类根包汇总（降级抽查用）
 * 输出文件写入被分析的结果目录（与 P0/P3 结果文件同目录）
 */
public class RunnerJarCompatibilityCheckTriage extends AbstractRunner {
    private static final Logger logger = LoggerFactory.getLogger(RunnerJarCompatibilityCheckTriage.class);

    // 结果文件各列序号，对应 RunnerJarCompatibilityCheckFast.FILE_HEADER_ARRAY
    private static final int IDX_ER_CONDITIONAL = 1;
    private static final int IDX_ER_JAR_PATH = 3;
    // 引用类在jar文件中的路径（格式：0001@xxx.jar/com/foo/Bar.class，用于T8定位class）
    private static final int IDX_ER_CLASS_IN_JAR = 2;
    private static final int IDX_EE_CLASS = 5;
    private static final int IDX_CHAIN = 6;
    // 优先级列序号（新版两文件格式中追加在最后一列）
    private static final int IDX_PRIORITY = 7;
    // A2引用位置列序号（最后追加列；旧版结果文件无本列）
    private static final int IDX_REFERENCE_POSITION = 8;
    // 旧版结果文件无"项目类依赖链"列时的列数
    private static final int COLUMN_NUM_WITHOUT_CHAIN = 6;

    // 项目类依赖链的分隔符，与 ClassUpstreamTracer 中 String.join(">", chainList) 一致
    private static final String CHAIN_SEPARATOR = ">";

    public static final String TRIAGE_FILE_NAME = "2.结果分层统计与决策单元" + JavaCG2Constants.EXT_MD;
    public static final String EMPTY_CHAIN_DIGEST_FILE_NAME = "3.链空记录按包汇总.tsv";
    // 人工确认清单（最终给人看的文件，每个决策单元一行，含建议定级与人工确认列）
    public static final String HUMAN_CHECKLIST_FILE_NAME = "4.人工确认清单" + JavaCG2Constants.EXT_MD;

    // 预降噪与预降级单元汇总文件名（命中噪音规则或全部条件装配的单元，不需要人工逐组确认，抽查用）
    public static final String PRE_REDUCED_SUMMARY_FILE_NAME = "5.预降噪与预降级单元汇总" + JavaCG2Constants.EXT_MD;

    /*
        2026-10-19新增：自动可达性判定的紧凑展示文本常量（genCompactReachabilityVerdict 的返回值）
        供清单预填回填、清单排序、分析包列共用（避免魔法字符串散落）
     */
    public static final String COMPACT_VERDICT_REACHABLE_FRAMEWORK = "可达(框架入口)→A";
    public static final String COMPACT_VERDICT_REACHABLE_APP = "可达(应用路径)→A/B";
    public static final String COMPACT_VERDICT_STATIC_UNREACHABLE = "静态不可达→C";
    public static final String COMPACT_VERDICT_KNOWN_IMPACT = "关键注解缺失→A";
    public static final String COMPACT_VERDICT_ENTRY_INVALID = "入口失效(注解类缺失)→A";
    public static final String COMPACT_VERDICT_INCONCLUSIVE = "静态证据不足";

    // 人工确认清单表头（2026-10-18新增“可达性判定(自动)”列：compat.auto.deep.dive启用时自动filled，未启用/失败时为空）
    public static final String[] HUMAN_CHECKLIST_HEADER_ARRAY = new String[]{
            "序号", "优先级", "记录数", "顶层入口类", "入口类归属", "组件归属", "缺失根包", "缺失类清单", "去重缺失类数", "涉及jar",
            "声明登记", "注解可见性",
            "建议定级(预填)", "可达性判定(自动)", "判定依据", "样例链", "人工确认结论", "备注",
            // 直接引用方归属（与入口类归属区分：入口类归属=顶层链首类，直接引用方归属=实际引用缺失类的类）
            "直接引用方归属", "项目类直接引用次数",
            // 升级前全量包基线比对（compat.baseline.dir 启用时）
            "升级前存在性", "升级删除类数"
    };

    // 预降噪与预降级单元汇总表头
    public static final String[] PRE_REDUCED_SUMMARY_HEADER_ARRAY = new String[]{
            "序号", "预填判定", "优先级", "记录数", "顶层入口类", "入口类归属", "缺失根包", "去重缺失类数", "涉及jar", "引用位置", "判定依据", "样例链",
            // 升级前全量包基线比对（compat.baseline.dir 启用时）
            "升级前存在性", "升级删除类数"
    };

    // 按涉及jar聚合视图小节标题（B3双视图：需人工确认单元按jar聚合，供批量降噪——一次确认整jar的探测类）
    public static final String JAR_AGG_VIEW_SECTION_TITLE =
            "## 按涉及jar聚合视图（需人工确认单元，供批量降噪：一次确认整jar的探测类，确认后可用compat_ignore_apply写入前缀）";

    // 按涉及jar聚合视图表头
    public static final String[] JAR_AGG_VIEW_HEADER_ARRAY = new String[]{
            "涉及jar", "缺失根包", "单元数", "记录数", "去重缺失类数", "顶层入口类"
    };

    // 样例链在结果文件中的最大展示长度
    // 注：按人工确认要求，样例链输出完整内容，不做省略

    // 兼容性检查结果目录路径，为null时自动探测当前目录下最新的 _jacg_o_jcc/_时间戳 目录
    private final String jccOutputDirPath;

    /*
        已有方法级解析产物目录（2026-11-07）：非空时自动可达性判定走无主库轻量索引，
        不重新解析 jar/不写 focused 小库；为 null 时保持原 focused 小库路径。
     */
    private File noDbParserOutputDir;

    /*
        类级数据源（Triage/分析包取证）：默认 class-only H2；
        no-db 模式由调用方设置 NoDbCompatClassDataProvider（复用方法级解析产物）。
     */
    private CompatClassDataProvider classDataProvider;

    /*
        升级前全量包基线索引（2026-11-14）：compat.baseline.dir 非空时加载；
        用于区分“升级删除（旧包有、新包无）”与“历史遗留（旧包也无）”。
     */
    private CompatibilityBaselineIndex baselineIndex;

    public RunnerJarCompatibilityCheckTriage(ConfigureWrapper configureWrapper, String jccOutputDirPath) {
        super(configureWrapper);
        this.jccOutputDirPath = jccOutputDirPath;
    }

    @Override
    protected boolean preHandle() {
        if (classDataProvider == null) {
            classDataProvider = new DbCompatClassDataProvider(dbOperWrapper)
                    .setProjectClassExpression(com.adrninistrator.jacg.compatibility.ProjectClassExpression.from(
                            configureWrapper, jccOutputDirPath));
        }
        // 不需要创建输出目录，结果写入被分析的结果目录
        return true;
    }

    /**
     * 设置已有方法级解析产物目录（有值时自动可达性判定复用该产物，不生成 focused 小库）
     */
    public void setNoDbParserOutputDir(File noDbParserOutputDir) {
        this.noDbParserOutputDir = noDbParserOutputDir;
    }

    /**
     * 设置类级数据源（Triage 分析包取证）；默认使用 class-only H2
     */
    public void setClassDataProvider(CompatClassDataProvider classDataProvider) {
        this.classDataProvider = classDataProvider;
    }

    @Override
    protected void configConfigureWrapper(ConfigureWrapper configureWrapper) {
        // 与快速模式检查（RunnerJarCompatibilityCheckFast）一致：主库为仅类模式写库，app.name 留空、使用 H2 数据库文件
        // （分析包的取证列需要访问主库，表名必须与快速模式写库时一致，否则会出现表不存在的错误）
        configureWrapper.useEmptyAppNameH2Db();
    }

    @Override
    protected void handle() {
        // 确定兼容性检查结果目录
        String resultDirPath = chooseResultDirPath();
        if (resultDirPath == null) {
            recordTaskFail();
            return;
        }
        logger.info("兼容性检查结果目录 {}", resultDirPath);

        // 加载升级前全量包基线索引（compat.baseline.dir 非空时启用）
        loadBaselineIndex();

        // 按优先级收集结果文件（优先 _P0~_P3 拆分文件，不存在时回退旧版单文件）
        Map<String, File> priorityFileMap = chooseResultFiles(resultDirPath);
        if (priorityFileMap.isEmpty()) {
            logger.error("在结果目录中未找到兼容性检查结果文件 {}", resultDirPath);
            recordTaskFail();
            return;
        }

        // 各优先级统计
        Map<String, PriorityStat> priorityStatMap = new LinkedHashMap<>();
        // 决策单元，key: 优先级|顶层入口类|缺失根包
        Map<String, DecisionUnit> decisionUnitMap = new LinkedHashMap<>();
        // 链空记录按包汇总，key: 优先级|缺失根包
        Map<String, EmptyChainPackageSummary> emptyChainSummaryMap = new LinkedHashMap<>();

        for (Map.Entry<String, File> entry : priorityFileMap.entrySet()) {
            String priority = entry.getKey();
            File resultFile = entry.getValue();
            if (resultFile.length() == 0) {
                logger.info("结果文件为空，跳过 {} {}", priority, resultFile.getName());
                continue;
            }
            if (!parseResultFile(priority, resultFile, priorityStatMap, decisionUnitMap, emptyChainSummaryMap)) {
                recordTaskFail();
                return;
            }
        }

        // 提前计算全部决策单元顶层入口类的jar归属（供噪音分类中的注解单元保护判定使用，与人工确认清单共用）
        Map<String, JarKindEnum> entryClassKindMap = genEntryClassKindMap(new ArrayList<>(decisionUnitMap.values()));

        // 决策单元噪音/降级分类（人工确认清单减量：命中噪音规则或全部条件装配的单元分流到汇总文件）
        classifyDecisionUnits(decisionUnitMap, entryClassKindMap);

        // 写分层统计与决策单元文件
        if (!writeTriageFile(resultDirPath, priorityStatMap, decisionUnitMap)) {
            recordTaskFail();
            return;
        }

        // 写链空记录按包汇总文件
        if (!writeEmptyChainDigestFile(resultDirPath, emptyChainSummaryMap)) {
            recordTaskFail();
            return;
        }

        /*
            2026-10-18新增：自动可达性判定（compat.auto.deep.dive启用时）
            对需人工确认的决策单元（noiseVerdict为空）执行focused深挖（生成方法级小库+可达性判定+focused_db_report.md），
            判定结论写入人工确认清单的"可达性判定(自动)"列——P2B单元的风险分界是链可达性而非优先级，
            自动判定消除"需人工逐单元判断该不该深挖"的步骤；失败返回null不影响检查主流程（该列为空）
         */
        Map<String, String> reachabilityVerdictMap = null;
        if (Boolean.TRUE.equals(configureWrapper.getMainConfig(com.adrninistrator.jacg.conf.enums.ConfigCompatKeyEnum.CKE_COMPAT_AUTO_DEEP_DIVE))) {
            reachabilityVerdictMap = autoReachabilityDeepDive(resultDirPath, decisionUnitMap);
        }

        // 2026-10-23 T14：扫描声明式SPI/自动配置登记（META-INF/services、spring.factories、AutoConfiguration.imports）
        // 用于在清单/决策单元标注"缺失类是否被配置声明登记"；扫描失败返回空集合，不影响检查主流程
        Set<String> declaredClassSet = CompatibilityDeclarationScanner.scanDeclaredClasses(collectCheckJarPathList());

        // 写人工确认清单（最终给人看的文件，含自动可达性判定列）并转Excel
        if (writeHumanChecklistFile(resultDirPath, decisionUnitMap, reachabilityVerdictMap, declaredClassSet)) {
            textFileToExcel(resultDirPath + File.separator + HUMAN_CHECKLIST_FILE_NAME);
        }

        // 生成AI分析包（0.分析总览.md + 2.决策单元_带预取证.md），AI 读文件即可完成研判
        // 2026-10-19：传入可达性判定结果，分析包（AI主工作台）的每单元行增加"可达性判定(自动)"列
        CompatAnalysisPackGenerator packGenerator = new CompatAnalysisPackGenerator(configureWrapper, classDataProvider);
        if (!packGenerator.write(resultDirPath, priorityStatMap, decisionUnitMap, reachabilityVerdictMap, declaredClassSet)) {
            recordTaskFail();
            return;
        }
        textFileToExcel(resultDirPath + File.separator + CompatAnalysisPackGenerator.PACK_FILE_NAME);
    }

    /*
        2026-10-18新增：对需人工确认的决策单元自动执行focused可达性判定（compat.auto.deep.dive）
        复用方法级深挖（RunnerGenFocusedMethodDb合并模式）：推导jar→生成方法级小库→可达性判定→focused_db_report.md
        单元key列表取noiseVerdict为空的单元（与人工确认清单口径一致）
        失败解耦：返回null（清单中可达性判定列为空），不影响检查主流程
     */
    private Map<String, String> autoReachabilityDeepDive(String resultDirPath, Map<String, DecisionUnit> decisionUnitMap) {
        try {
            List<String> confirmUnitKeyList = new ArrayList<>();
            for (Map.Entry<String, DecisionUnit> entry : decisionUnitMap.entrySet()) {
                if (entry.getValue().noiseVerdict == null) {
                    confirmUnitKeyList.add(entry.getKey());
                }
            }
            if (confirmUnitKeyList.isEmpty()) {
                logger.info("自动可达性判定：无需要人工确认的决策单元，跳过");
                return Collections.emptyMap();
            }
            logger.info("自动可达性判定开始：需人工确认单元 {} 个（约每单元13秒）", confirmUnitKeyList.size());

            RunnerGenFocusedMethodDb focusedRunner = new RunnerGenFocusedMethodDb(configureWrapper, resultDirPath, null);
            focusedRunner.setUnitKeyList(confirmUnitKeyList);
            // 默认流程已做过方法级解析时，复用解析产物做判定，避免重复解析+写focused小库
            if (noDbParserOutputDir != null) {
                focusedRunner.setNoDbParserOutputDir(noDbParserOutputDir);
            }
            if (!focusedRunner.run()) {
                logger.warn("自动可达性判定执行失败（不影响检查结果，清单中可达性判定列为空）");
                return null;
            }

            // 单元key → 判定结果常量 → 紧凑展示文本（完整文本见focused_db_report.md）
            Map<String, String> verdictMap = new LinkedHashMap<>();
            Map<String, String> rawVerdictMap = focusedRunner.getUnitReachabilityVerdictMap();
            for (String unitKey : confirmUnitKeyList) {
                String verdict = rawVerdictMap.get(unitKey);
                if (verdict != null) {
                    verdictMap.put(unitKey, genCompactReachabilityVerdict(verdict));
                }
            }
            logger.info("自动可达性判定完成：判定成功单元 {} / {} 个，明细见 focused_db_report.md", verdictMap.size(), confirmUnitKeyList.size());
            return verdictMap;
        } catch (Exception e) {
            logger.warn("自动可达性判定执行异常（不影响检查结果，清单中可达性判定列为空）", e);
            return null;
        }
    }

    // 生成可达性判定的紧凑展示文本（用于人工确认清单列；完整判定文本见focused_db_report.md）
    public static String genCompactReachabilityVerdict(String verdict) {
        if (verdict == null) {
            return "";
        }
        switch (verdict) {
            case com.adrninistrator.jacg.dto.compatibility.ReachabilityVerdict.VERDICT_REACHABLE_FRAMEWORK:
                return COMPACT_VERDICT_REACHABLE_FRAMEWORK;
            case com.adrninistrator.jacg.dto.compatibility.ReachabilityVerdict.VERDICT_REACHABLE_APP:
                return COMPACT_VERDICT_REACHABLE_APP;
            case com.adrninistrator.jacg.dto.compatibility.ReachabilityVerdict.VERDICT_STATIC_UNREACHABLE:
                return COMPACT_VERDICT_STATIC_UNREACHABLE;
            case com.adrninistrator.jacg.dto.compatibility.ReachabilityVerdict.VERDICT_KNOWN_IMPACT:
                return COMPACT_VERDICT_KNOWN_IMPACT;
            case com.adrninistrator.jacg.dto.compatibility.ReachabilityVerdict.VERDICT_ENTRY_INVALID:
                return COMPACT_VERDICT_ENTRY_INVALID;
            default:
                return COMPACT_VERDICT_INCONCLUSIVE;
        }
    }

    /*
        2026-10-19新增：自动可达性判定的严重度档位（人工确认清单排序用）
        0=可达/关键注解缺失（A级，置顶）；1=静态证据不足/未判定（中档）；2=静态不可达（可降级，置底）
        通用规则：P2B单元的风险分界是链可达性而非优先级/记录数，可达单元必须排在清单最前
     */
    private static int reachabilitySeverityRank(String compactVerdict) {
        if (StringUtils.isBlank(compactVerdict)) {
            return 1;
        }
        switch (compactVerdict) {
            case COMPACT_VERDICT_REACHABLE_FRAMEWORK:
            case COMPACT_VERDICT_REACHABLE_APP:
            case COMPACT_VERDICT_KNOWN_IMPACT:
            case COMPACT_VERDICT_ENTRY_INVALID:
                return 0;
            case COMPACT_VERDICT_STATIC_UNREACHABLE:
                return 2;
            default:
                return 1;
        }
    }

    /*
        2026-10-19新增：自动可达性判定结论回填/修饰"建议定级(预填)"
        背景：P2B且无条件装配/无链接期/注解位置特征时预填为空，可达单元读起来像"未分类低优先级"，AI按预填筛选会漏
        预填为空时按判定回填（可达→A，静态不可达→C?）；预填非空时追加判定信息不覆盖（预填仅供参考人工可改判）
     */
    private static String applyReachability2SuggestedVerdict(String suggestedVerdict, String compactVerdict) {
        if (StringUtils.isBlank(compactVerdict)) {
            return suggestedVerdict;
        }
        boolean reachable = COMPACT_VERDICT_REACHABLE_FRAMEWORK.equals(compactVerdict)
                || COMPACT_VERDICT_REACHABLE_APP.equals(compactVerdict)
                || COMPACT_VERDICT_KNOWN_IMPACT.equals(compactVerdict)
                || COMPACT_VERDICT_ENTRY_INVALID.equals(compactVerdict);
        boolean staticUnreachable = COMPACT_VERDICT_STATIC_UNREACHABLE.equals(compactVerdict);
        if (StringUtils.isBlank(suggestedVerdict)) {
            if (reachable) {
                return "A（自动判定：" + compactVerdict + "）";
            }
            if (staticUnreachable) {
                return "C?（自动判定：静态不可达，可降级）";
            }
            return suggestedVerdict;
        }
        if (reachable) {
            return suggestedVerdict + "；自动判定可达→建议至少A";
        }
        if (staticUnreachable) {
            return suggestedVerdict + "；自动判定静态不可达→可降级C";
        }
        return suggestedVerdict;
    }

    // 生成决策单元key（优先级|顶层入口类|缺失根包，与decisionUnitMap的key一致）
    private static String genUnitKey(DecisionUnit unit) {
        return unit.priority + "|" + unit.entryClass + "|" + unit.missingRoot;
    }

    // 解析一个结果文件并累计各类聚合数据
    /**
     * 加载升级前全量包基线索引（2026-11-14）
     * compat.baseline.dir 为空时跳过；加载失败不影响检查主流程
     */
    private void loadBaselineIndex() {
        try {
            String baselineDir = configureWrapper.getMainConfig(ConfigCompatKeyEnum.CKE_COMPAT_BASELINE_DIR);
            if (StringUtils.isBlank(baselineDir)) {
                return;
            }
            baselineIndex = CompatibilityBaselineIndex.load(new File(baselineDir.trim()));
        } catch (Exception e) {
            logger.warn("加载升级前基线包失败，跳过基线比对", e);
            baselineIndex = null;
        }
    }

    private boolean parseResultFile(String priority, File resultFile, Map<String, PriorityStat> priorityStatMap,
                                    Map<String, DecisionUnit> decisionUnitMap, Map<String, EmptyChainPackageSummary> emptyChainSummaryMap) {
        List<String> lines = JavaCG2FileUtil.readFile2List(resultFile.getAbsolutePath(), JavaCG2Constants.FLAG_HASHTAG);
        if (JavaCG2Util.isCollectionEmpty(lines)) {
            logger.warn("结果文件内容为空 {}", resultFile.getAbsolutePath());
            return true;
        }

        // 首行为表头，跳过
        int totalInFile = 0;
        for (int i = 1; i < lines.size(); i++) {
            String line = lines.get(i);
            if (StringUtils.isBlank(line)) {
                continue;
            }
            String[] columns = line.split(JavaCG2Constants.FLAG_TAB, -1);
            if (columns.length < COLUMN_NUM_WITHOUT_CHAIN) {
                logger.warn("结果文件存在列数不足的行，跳过 {} 行号 {} 内容 {}", resultFile.getName(), i + 1, StringUtils.abbreviate(line, 100));
                continue;
            }

            // 新版两文件格式中优先级在最后一列，旧版拆分文件使用文件名中的优先级
            String linePriority = columns.length > IDX_PRIORITY && StringUtils.isNotBlank(columns[IDX_PRIORITY]) ? columns[IDX_PRIORITY] : priority;
            if (CompatibilityPriorityEnum.FILTERED.getCode().equals(linePriority)) {
                // 被过滤的记录不参与聚合统计
                continue;
            }
            PriorityStat stat = priorityStatMap.computeIfAbsent(linePriority, k -> new PriorityStat());

            String eeClassName = columns[IDX_EE_CLASS];
            String chain = columns.length > IDX_CHAIN ? columns[IDX_CHAIN] : "";
            totalInFile++;
            stat.total++;
            stat.distinctEeClasses.add(eeClassName);
            if (StringUtils.isNotBlank(columns[IDX_ER_CONDITIONAL])) {
                stat.conditionalCount++;
            }

            if (StringUtils.isBlank(chain)) {
                // 链空：按缺失根包汇总
                stat.chainEmptyCount++;
                String missingRoot = genMissingRootPackage(eeClassName);
                String key = linePriority + "|" + missingRoot;
                EmptyChainPackageSummary summary = emptyChainSummaryMap.computeIfAbsent(key,
                        k -> new EmptyChainPackageSummary(linePriority, missingRoot, eeClassName));
                summary.count++;
                summary.distinctEeClasses.add(eeClassName);
                summary.jarFileNames.add(genJarFileName(columns[IDX_ER_JAR_PATH]));
            } else {
                // 链非空：聚合决策单元
                stat.chainNonEmptyCount++;
                String entryClass = StringUtils.substringBefore(chain, CHAIN_SEPARATOR);
                String missingRoot = genMissingRootPackage(eeClassName);
                String key = linePriority + "|" + entryClass + "|" + missingRoot;
                DecisionUnit unit = decisionUnitMap.computeIfAbsent(key,
                        k -> new DecisionUnit(linePriority, entryClass, missingRoot, chain));
                unit.count++;
                if (StringUtils.isNotBlank(columns[IDX_ER_CONDITIONAL])) {
                    unit.conditionalCount++;
                    unit.conditionalValues.add(columns[IDX_ER_CONDITIONAL]);
                }
                // A2引用位置聚合（旧版结果文件无本列时忽略）
                if (columns.length > IDX_REFERENCE_POSITION && StringUtils.isNotBlank(columns[IDX_REFERENCE_POSITION])) {
                    unit.positionSet.addAll(Arrays.asList(columns[IDX_REFERENCE_POSITION].split(",")));
                    // T8：记录注解使用点样本，用于按字节码判定注解可见性（不需要找到缺失的注解类）
                    if (columns[IDX_REFERENCE_POSITION].contains(ClassReferencePositionEnum.CRPE_ANNOTATION.getPosition())
                            && unit.annotationUsageList.size() < 50) {
                        String innerPath = genClassInnerPath(columns.length > IDX_ER_CLASS_IN_JAR ? columns[IDX_ER_CLASS_IN_JAR] : null,
                                columns[0]);
                        unit.annotationUsageList.add(new String[]{columns[IDX_ER_JAR_PATH], innerPath, eeClassName});
                    }
                }
                unit.distinctEeClasses.add(eeClassName);
                // 升级前基线比对：旧包有、新包无 → 升级删除；旧包也无 → 历史遗留
                // JDK 类由目标环境库判定，旧发布包不包含，标记为“不适用”，不能判为历史遗留
                if (baselineIndex != null) {
                    unit.baselineCompared = true;
                    if (CompatibilityClassUtil.isJdkClass(eeClassName, baselineIndex)) {
                        unit.jdkBaselineNotApplicableCount++;
                    } else if (baselineIndex.containsClass(eeClassName)) {
                        unit.removedInUpgradeCount++;
                        unit.removedInUpgradeClasses.add(eeClassName);
                    } else {
                        unit.preExistingCount++;
                    }
                }
                unit.jarFileNames.add(genJarFileName(columns[IDX_ER_JAR_PATH]));
                // 直接引用方归属：按引用类所在 jar 路径判定（应用jar/lib jar/未知）
                JarKindEnum directReferrerKind = genDirectReferrerKind(columns[IDX_ER_JAR_PATH]);
                unit.directReferrerKindCountMap.merge(directReferrerKind.getKindName(), 1, Integer::sum);
                if (directReferrerKind == JarKindEnum.APP_JAR) {
                    unit.directProjectRefCount++;
                }
            }
        }
        logger.info("结果文件解析完毕 {} {} 记录数 {}", priority, resultFile.getName(), totalInFile);
        return true;
    }

    // 直接引用方归属：jar 路径包含 /lib/ 视为 lib jar，空路径为未知，其余为应用jar
    private JarKindEnum genDirectReferrerKind(String jarPath) {
        if (StringUtils.isBlank(jarPath)) {
            return JarKindEnum.UNKNOWN;
        }
        String normalized = jarPath.replace('\\', '/');
        return normalized.contains("/lib/") ? JarKindEnum.LIB_JAR : JarKindEnum.APP_JAR;
    }

    // 组件归属（2026-10-23 T7）：应用代码/组织内部组件/第三方框架/未知
    private String genComponentKind(JarKindEnum entryClassKind, String entryClass, List<String> organizationPackagePrefixList) {
        return ComponentAttributionUtil.genComponentKind(entryClassKind, entryClass, organizationPackagePrefixList);
    }

    /**
     * 解析引用类在jar中的内部路径（T8）
     * 输入格式：0001@xxx.jar/com/foo/Bar.class 或 xxx.jar/com/foo/Bar.class；为空时按类名回退
     */
    private String genClassInnerPath(String refClassInJarPath, String refClassName) {
        if (StringUtils.isNotBlank(refClassInJarPath)) {
            String path = refClassInJarPath;
            int atIndex = path.indexOf('@');
            if (atIndex >= 0) {
                path = path.substring(atIndex + 1);
            }
            int slashIndex = path.indexOf('/');
            if (slashIndex >= 0) {
                return path.substring(slashIndex + 1);
            }
            return path;
        }
        return refClassName == null ? "" : refClassName.replace('.', '/') + ".class";
    }

    // 从 jar_info 获取本次检查涉及的 jar 文件路径（T14 声明式SPI/自动配置扫描用）
    private List<String> collectCheckJarPathList() {
        List<String> jarPathList = new ArrayList<>();
        try {
            for (String jarFullPath : classDataProvider.queryAllJarFullPathList()) {
                if (StringUtils.isNotBlank(jarFullPath) && new File(jarFullPath).isFile()) {
                    jarPathList.add(jarFullPath);
                }
            }
        } catch (Exception e) {
            logger.warn("查询jar_info失败，跳过声明式SPI/自动配置扫描", e);
        }
        return jarPathList;
    }

    // 生成缺失类根包（包名前3段，不足3段时用完整类名）
    private String genMissingRootPackage(String eeClassName) {
        String[] segments = StringUtils.split(eeClassName, '.');
        if (segments == null || segments.length < 3) {
            return eeClassName;
        }
        return segments[0] + "." + segments[1] + "." + segments[2];
    }

    // 从jar完整路径取文件名（兼容两种分隔符）
    private String genJarFileName(String jarFullPath) {
        if (jarFullPath == null) {
            return "";
        }
        String normalized = jarFullPath.replace('\\', '/');
        return StringUtils.substringAfterLast(normalized, "/");
    }

    // 注：按人工确认要求，样例链输出完整内容，不做省略

    // 写分层统计与决策单元文件
    private boolean writeTriageFile(String resultDirPath, Map<String, PriorityStat> priorityStatMap,
                                    Map<String, DecisionUnit> decisionUnitMap) {
        String filePath = resultDirPath + File.separator + TRIAGE_FILE_NAME;
        // 决策单元按记录数倒序
        List<DecisionUnit> sortedUnits = new ArrayList<>(decisionUnitMap.values());
        sortedUnits.sort(Comparator.comparingInt((DecisionUnit u) -> u.count).reversed());

        try (BufferedWriter writer = JavaCG2FileUtil.genBufferedWriter(filePath)) {
            StringBuilder sb = new StringBuilder(8192);
            sb.append("# 兼容性检查结果分层统计与决策单元\n\n");
            sb.append("> 由 ").append(getClass().getSimpleName()).append(" 生成；记录数不等于决策数，先看第2节的决策单元。\n\n");

            // 1. 分层统计
            sb.append("## 1. 分层统计\n\n");
            sb.append("|优先级|总记录数|链非空(人工排查主战场)|链空(降级抽查)|@ConditionalOnClass(可预期可选依赖)|去重缺失类数|\n");
            sb.append("|---|---|---|---|---|---|\n");
            int totalAll = 0;
            int chainNonEmptyAll = 0;
            for (Map.Entry<String, PriorityStat> entry : priorityStatMap.entrySet()) {
                PriorityStat stat = entry.getValue();
                sb.append("|").append(entry.getKey()).append("|").append(stat.total).append("|").append(stat.chainNonEmptyCount)
                        .append("|").append(stat.chainEmptyCount).append("|").append(stat.conditionalCount)
                        .append("|").append(stat.distinctEeClasses.size()).append("|\n");
                totalAll += stat.total;
                chainNonEmptyAll += stat.chainNonEmptyCount;
            }
            sb.append("|合计|").append(totalAll).append("|").append(chainNonEmptyAll).append("|").append(totalAll - chainNonEmptyAll)
                    .append("|-|-|\n\n");

            // 2. 决策单元
            sb.append("## 2. 决策单元（链非空记录按 顶层入口类 × 缺失根包 聚合，按记录数倒序，共 ").append(sortedUnits.size()).append(" 组）\n\n");
            sb.append("|记录数|优先级|顶层入口类|缺失根包|去重缺失类数|涉及jar|引用位置|样例链|\n");
            sb.append("|---|---|---|---|---|---|---|---|\n");
            for (DecisionUnit unit : sortedUnits) {
                sb.append("|").append(unit.count).append("|").append(unit.priority).append("|").append(unit.entryClass)
                        .append("|").append(unit.missingRoot).append("|").append(unit.distinctEeClasses.size())
                        .append("|").append(StringUtils.join(unit.jarFileNames, "，"))
                        .append("|").append(unit.genPositionText())
                        .append("|").append(unit.sampleChain).append("|\n");
            }
            sb.append("\n## 3. 链空记录汇总\n\n见同目录文件 `").append(EMPTY_CHAIN_DIGEST_FILE_NAME).append("`（按缺失根包一行一条，抽查即可）\n");

            writer.write(sb.toString());
            logger.info("分层统计与决策单元文件生成完毕 {} 决策单元数 {}", filePath, sortedUnits.size());
            return true;
        } catch (Exception e) {
            logger.error("写分层统计与决策单元文件失败 {} ", filePath, e);
            return false;
        }
    }

    /*
        决策单元噪音/降级分类（人工确认清单减量）
        规则（按优先级）：
        1. A2注解引用单元保护：全部缺失类为注解引用（position=annotation）且顶层入口类为项目类（应用jar或匹配组织内部包前缀）
           → 不自动降噪/降级，保留在人工确认清单（项目代码使用缺失注解=框架可能在运行时处理被注解方法，需人工确认）
        2. 全部记录带条件装配 → D-条件装配可预期（分流到预降级汇总文件）
        3. 单元内全部缺失类命中内置噪音规则，且项目代码未直接引用 → E-噪音类别（分流到预降噪汇总文件）
           （项目代码直接引用时保留人工确认：真实使用中的缺失类可能是运行期风险）
        4. 其余（noiseVerdict 为 null）保留在人工确认清单
        宁可少标不漏标：任一缺失类不命中噪音规则则整个单元保留人工确认；
        硬约束（组织内部包、javax.annotation.PostConstruct/Resource 永不命中噪音）在 NoiseCategoryEnum.match 中强制
     */
    private void classifyDecisionUnits(Map<String, DecisionUnit> decisionUnitMap, Map<String, JarKindEnum> entryClassKindMap) {
        List<String> organizationPackagePrefixList = configureWrapper.getOtherConfigList(OtherConfigFileUseListEnum.OCFULE_COMPATIBILITY_ORGANIZATION_PACKAGE_PREFIX);
        int noiseNum = 0;
        int conditionalNum = 0;
        int annotationProtectedNum = 0;
        int libOnlyNoiseNum = 0;
        int baselinePreExistingNum = 0;
        for (DecisionUnit unit : decisionUnitMap.values()) {
            // 规则0（D4）：lib-only 预分类
            // 项目类直接引用=0、直接引用方全部为 lib jar 且非组织内部组件，且缺失类命中已知编译期/构建元数据噪音 → 预降噪
            // 注意：不做“所有 lib-only 单元都降级”，否则会误伤组织内部组件与 jboss/javafx 等可达依赖
            String libOnlyNoiseVerdict = genLibOnlyNoiseVerdict(unit, organizationPackagePrefixList);
            if (libOnlyNoiseVerdict != null) {
                unit.noiseVerdict = libOnlyNoiseVerdict;
                libOnlyNoiseNum++;
                continue;
            }
            // 规则1：注解引用单元保护（全部位置为annotation且入口类为项目类时不自动降噪/降级）
            // 已知影响注解（PostConstruct等）通过P1优先级+NoiseCategoryEnum硬约束已保护；
            // 本规则保护其他注解（如项目使用的第三方注解在新版本被移除）：项目代码的被注解方法可能被框架调起
            if (isProtectedAnnotationUnit(unit, entryClassKindMap, organizationPackagePrefixList)) {
                annotationProtectedNum++;
                continue;
            }
            // 规则2：全部记录带条件装配 → 预降级 D（可预期可选依赖）
            if (unit.count > 0 && unit.conditionalCount >= unit.count) {
                unit.noiseVerdict = "D-条件装配可预期（" + unit.conditionalCount + "/" + unit.count + " 条带@ConditionalOnClass）";
                conditionalNum++;
                continue;
            }
            // 规则3：单元内全部缺失类命中噪音规则，且项目代码未直接引用 → 预降噪 E
            // 项目代码直接引用缺失类时不能自动降噪：真实使用中的类缺失可能是运行期风险（如 jakarta.persistence/javax.inject）
            Map<String, Integer> categoryCountMap = new LinkedHashMap<>();
            boolean allNoise = unit.directProjectRefCount == 0 && !unit.distinctEeClasses.isEmpty();
            boolean allAnnotationReference = unit.isAllAnnotationReference();
            for (String eeClassName : unit.distinctEeClasses) {
                NoiseCategoryEnum noiseCategoryEnum = NoiseCategoryEnum.match(eeClassName, organizationPackagePrefixList,
                        allAnnotationReference);
                if (noiseCategoryEnum == null) {
                    allNoise = false;
                    break;
                }
                categoryCountMap.merge(noiseCategoryEnum.getCategoryName(), 1, Integer::sum);
            }
            if (allNoise) {
                String topCategory = categoryCountMap.entrySet().stream().max(Map.Entry.comparingByValue()).get().getKey();
                unit.noiseVerdict = "E-" + topCategory;
                noiseNum++;
                continue;
            }
            // 规则4（2026-11-14）：旧包视为已知可运行基线；旧包也无 → 预降级
            // 保护：JDK 类（旧包不含、由目标环境库判定）、超类/接口链接期引用、组织内部包、P0/P1、项目代码直接引用不自动降级
            // 注意：旧包无该类只说明旧包未提供，不能直接断定“非本次升级引入”；新代码可能新增引用
            if (baselineIndex != null && unit.noiseVerdict == null && unit.removedInUpgradeCount == 0
                    && unit.preExistingCount > 0
                    && unit.jdkBaselineNotApplicableCount == 0
                    && unit.directProjectRefCount == 0
                    && !unit.hasLinkPosition()
                    && !containsOrganizationClass(unit.distinctEeClasses, organizationPackagePrefixList)
                    && !"P0".equals(unit.priority) && !"P1".equals(unit.priority)) {
                unit.noiseVerdict = "E-历史遗留（旧包也无，需确认是否新增引用）";
                baselinePreExistingNum++;
            }
        }
        logger.info("决策单元分类完毕：总数 {} 需人工确认 {} 预降噪 {} 预降级（条件装配） {} 注解保护 {} lib-only预分类 {} 基线历史遗留 {}",
                decisionUnitMap.size(), decisionUnitMap.size() - noiseNum - conditionalNum - libOnlyNoiseNum - baselinePreExistingNum,
                noiseNum + libOnlyNoiseNum + baselinePreExistingNum, conditionalNum, annotationProtectedNum, libOnlyNoiseNum,
                baselinePreExistingNum);
    }

    /**
     * D4 lib-only 预分类：返回噪音判定文本；不满足返回 null。
     * 条件：
     * 1. 项目类直接引用=0；
     * 2. 直接引用方全部为 lib jar；
     * 3. 不含超类/接口等链接期引用；
     * 4. 全部缺失类命中已知编译期注解/构建元数据噪音（按 allAnnotationReference=true 匹配，
     *    因为引用来自 lib 内部，方法体中的出现通常是编译期注解的残留常量）。
     * 组织内部保护由 NoiseCategoryEnum.match 对“缺失类”的硬约束完成（组织内部类不会命中）。
     */
    private String genLibOnlyNoiseVerdict(DecisionUnit unit, List<String> organizationPackagePrefixList) {
        if (unit.count <= 0 || unit.directProjectRefCount > 0 || unit.hasLinkPosition()) {
            return null;
        }
        if (unit.directReferrerKindCountMap.getOrDefault(JarKindEnum.LIB_JAR.getKindName(), 0) < unit.count) {
            return null;
        }
        Map<String, Integer> categoryCountMap = new LinkedHashMap<>();
        for (String eeClassName : unit.distinctEeClasses) {
            NoiseCategoryEnum noiseCategoryEnum = NoiseCategoryEnum.match(eeClassName, organizationPackagePrefixList, true);
            if (noiseCategoryEnum == null) {
                return null;
            }
            categoryCountMap.merge(noiseCategoryEnum.getCategoryName(), 1, Integer::sum);
        }
        if (categoryCountMap.isEmpty()) {
            return null;
        }
        String topCategory = categoryCountMap.entrySet().stream().max(Map.Entry.comparingByValue()).get().getKey();
        return "E-" + topCategory;
    }

    /**
     * 单元内是否包含组织内部包类（前缀来自配置，代码不写死具体组织）
     */
    private boolean containsOrganizationClass(Set<String> classNames, List<String> organizationPackagePrefixList) {
        if (classNames == null || organizationPackagePrefixList == null || organizationPackagePrefixList.isEmpty()) {
            return false;
        }
        for (String className : classNames) {
            if (CompatibilityClassUtil.startsWithAnyPrefix(className, organizationPackagePrefixList)) {
                return true;
            }
        }
        return false;
    }

    // 判断是否为受保护的注解引用单元：全部位置为annotation且顶层入口类为项目类
    // 保护条件（满足任一即为项目类）：入口类归属为应用jar（entryClassKindMap）、或入口类名匹配组织内部包前缀
    private boolean isProtectedAnnotationUnit(DecisionUnit unit, Map<String, JarKindEnum> entryClassKindMap,
                                              List<String> organizationPackagePrefixList) {
        // 全部位置为注解引用
        if (!unit.isAllAnnotationReference()) {
            return false;
        }
        // 入口类归属为应用jar
        if (entryClassKindMap != null && entryClassKindMap.getOrDefault(unit.entryClass, JarKindEnum.UNKNOWN) == JarKindEnum.APP_JAR) {
            return true;
        }
        // 入口类名匹配组织内部包前缀
        if (organizationPackagePrefixList != null) {
            for (String prefix : organizationPackagePrefixList) {
                if (com.adrninistrator.jacg.compatibility.ComponentAttributionUtil.isUnderProjectPrefix(unit.entryClass, prefix)) {
                    return true;
                }
            }
        }
        return false;
    }

    // 写人工确认清单文件（最终给人看的文件，每个决策单元一行，含建议定级与人工确认列）
    private boolean writeHumanChecklistFile(String resultDirPath, Map<String, DecisionUnit> decisionUnitMap,
                                            Map<String, String> reachabilityVerdictMap, Set<String> declaredClassSet) {
        String filePath = resultDirPath + File.separator + HUMAN_CHECKLIST_FILE_NAME;
        List<DecisionUnit> sortedUnits = new ArrayList<>(decisionUnitMap.values());
        /*
            2026-10-19新增：启用自动可达性判定时按严重度排序（可达/关键注解→静态证据不足/未判定→静态不可达，档内按记录数倒序）
            可达单元记录数可能很少（如单记录的工具类缺失），原按记录数排序会被压到清单尾部导致漏看；未启用时维持原排序（行为不变）
         */
        if (reachabilityVerdictMap != null) {
            sortedUnits.sort(Comparator
                    .comparingInt((DecisionUnit u) -> reachabilitySeverityRank(reachabilityVerdictMap.getOrDefault(genUnitKey(u), "")))
                    .thenComparing(Comparator.comparingInt((DecisionUnit u) -> u.count).reversed()));
        } else {
            sortedUnits.sort(Comparator.comparingInt((DecisionUnit u) -> u.count).reversed());
        }

        // 分流：预降噪/预降级（noiseVerdict 非空）的单元不进入人工确认清单，写入汇总文件供抽查
        List<DecisionUnit> preReducedUnits = new ArrayList<>();
        // 2026-10-23 T7：组件归属判定需要组织内部包前缀（组织内部组件）
        List<String> organizationPackagePrefixList = configureWrapper.getOtherConfigList(OtherConfigFileUseListEnum.OCFULE_COMPATIBILITY_ORGANIZATION_PACKAGE_PREFIX);
        // 需人工确认的单元（noiseVerdict 为空），供按涉及jar聚合视图使用
        List<DecisionUnit> confirmUnits = new ArrayList<>();

        // 一次批量查询全部单元顶层入口类的jar归属（应用jar/lib jar/未知；查询失败时返回空Map，归属显示为"未知"）
        Map<String, JarKindEnum> entryClassKindMap = genEntryClassKindMap(sortedUnits);

        try (WriterSupportHeader writer = new WriterSupportHeader(filePath,
                StringUtils.join(HUMAN_CHECKLIST_HEADER_ARRAY, JavaCG2Constants.FLAG_TAB))) {
            int seq = 0;
            for (DecisionUnit unit : sortedUnits) {
                if (unit.noiseVerdict != null) {
                    preReducedUnits.add(unit);
                    continue;
                }
                confirmUnits.add(unit);
                seq++;
                // 建议定级（预填）：全部记录带条件装配→B；P1→A重点确认；P0→A?需确认触发路径；部分条件装配→B?
                // A2：含超类/接口位置→A?（链接期失败，必现）；全部为注解引用→C?（注解缺失，JVM静默丢弃）
                // 入口类归属（应用jar/lib jar/未知）
                JarKindEnum entryClassKind = entryClassKindMap.getOrDefault(unit.entryClass, JarKindEnum.UNKNOWN);
                // 自动可达性判定（compat.auto.deep.dive启用时自动填充；2026-10-18新增）
                String reachabilityVerdict = reachabilityVerdictMap == null ? ""
                        : reachabilityVerdictMap.getOrDefault(genUnitKey(unit), "");
                // 建议定级（预填）：原有规则判定后用自动可达性判定回填/修饰（2026-10-19新增，防预填为空的可达单元被漏看）
                String suggestedVerdict = applyReachability2SuggestedVerdict(chooseSuggestedVerdict(unit, entryClassKind), reachabilityVerdict);
                // 判定依据
                String reason = "链非空(可追溯到项目类)；条件装配" + unit.conditionalCount + "/" + unit.count + "条；优先级" + unit.priority
                        + "；入口类归属" + entryClassKind.getKindName()
                        + (unit.positionSet.isEmpty() ? "" : "；引用位置" + unit.genPositionText());
                String componentKind = genComponentKind(entryClassKind, unit.entryClass, organizationPackagePrefixList);
                writer.writeDataInLine(String.valueOf(seq),
                        unit.priority,
                        String.valueOf(unit.count),
                        unit.entryClass,
                        entryClassKind.getKindName(),
                        componentKind,
                        unit.missingRoot,
                        StringUtils.join(unit.distinctEeClasses, "，"),
                        String.valueOf(unit.distinctEeClasses.size()),
                        StringUtils.join(unit.jarFileNames, "，"),
                        unit.genDeclarationInfo(declaredClassSet),
                        unit.genAnnotationVisibility(),
                        suggestedVerdict,
                        reachabilityVerdict,
                        reason,
                        unit.sampleChain,
                        "",
                        "",
                        unit.genDirectReferrerKindText(),
                        String.valueOf(unit.directProjectRefCount),
                        unit.genBaselineStatus(),
                        String.valueOf(unit.removedInUpgradeClasses.size()));
            }
            logger.info("人工确认清单生成完毕 {} 条数 {}（预降噪/预降级分流 {} 条，自动可达性判定{}）", filePath, seq, preReducedUnits.size(),
                    reachabilityVerdictMap == null ? "未启用" : "已启用");
        } catch (Exception e) {
            logger.error("写人工确认清单文件失败 {} ", filePath, e);
            return false;
        }

        // 写预降噪与预降级单元汇总文件（含按涉及jar聚合视图小节；有分流单元或需人工确认单元时生成）
        return writePreReducedSummaryFile(resultDirPath, preReducedUnits, confirmUnits);
    }

    /*
        写预降噪与预降级单元汇总文件
        内容：①命中噪音规则或全部条件装配的单元（抽查用，不需要逐组确认）
              ②按涉及jar聚合视图小节（B3双视图）：需人工确认单元按 涉及jar×缺失根包 聚合，
                供批量降噪——同一jar的探测类引用（入口类各异）聚成一行，一次确认整jar（如okhttp平台探测）
     */
    private boolean writePreReducedSummaryFile(String resultDirPath, List<DecisionUnit> preReducedUnits, List<DecisionUnit> confirmUnits) {
        if (preReducedUnits.isEmpty() && confirmUnits.isEmpty()) {
            return true;
        }
        String filePath = resultDirPath + File.separator + PRE_REDUCED_SUMMARY_FILE_NAME;
        // 需人工确认单元按涉及jar聚合
        Map<String, JarAggSummary> jarAggSummaryMap = aggregateConfirmUnitsByJar(confirmUnits);
        try (WriterSupportHeader writer = new WriterSupportHeader(filePath,
                StringUtils.join(preReducedUnits.isEmpty() ? JAR_AGG_VIEW_HEADER_ARRAY : PRE_REDUCED_SUMMARY_HEADER_ARRAY,
                        JavaCG2Constants.FLAG_TAB))) {
            int seq = 0;
            if (!preReducedUnits.isEmpty()) {
                // 一次批量查询分流单元顶层入口类的jar归属
                Map<String, JarKindEnum> entryClassKindMap = genEntryClassKindMap(preReducedUnits);
                for (DecisionUnit unit : preReducedUnits) {
                    seq++;
                    writer.writeDataInLine(String.valueOf(seq),
                            unit.noiseVerdict,
                            unit.priority,
                            String.valueOf(unit.count),
                            unit.entryClass,
                            entryClassKindMap.getOrDefault(unit.entryClass, JarKindEnum.UNKNOWN).getKindName(),
                            unit.missingRoot,
                            String.valueOf(unit.distinctEeClasses.size()),
                            StringUtils.join(unit.jarFileNames, "，"),
                            unit.genPositionText(),
                            "链非空(可追溯到项目类)；条件装配" + unit.conditionalCount + "/" + unit.count + "条；优先级" + unit.priority,
                            unit.sampleChain,
                            unit.genBaselineStatus(),
                            String.valueOf(unit.removedInUpgradeClasses.size()));
                }
                logger.info("预降噪与预降级单元汇总生成完毕 {} 条数 {}", filePath, seq);
            }
            // 按涉及jar聚合视图小节（需人工确认单元供批量降噪；与人工确认清单同一批数据的第二种聚合，不新增需确认条数）
            if (!jarAggSummaryMap.isEmpty()) {
                if (!preReducedUnits.isEmpty()) {
                    writer.writeLine("");
                }
                writer.writeLine(JAR_AGG_VIEW_SECTION_TITLE);
                writer.writeLine(StringUtils.join(JAR_AGG_VIEW_HEADER_ARRAY, JavaCG2Constants.FLAG_TAB));
                for (JarAggSummary summary : jarAggSummaryMap.values()) {
                    writer.writeDataInLine(summary.jarFileName,
                            summary.missingRoot,
                            String.valueOf(summary.unitNum),
                            String.valueOf(summary.count),
                            String.valueOf(summary.distinctEeClasses.size()),
                            StringUtils.join(summary.entryClasses, "，"));
                }
                logger.info("按涉及jar聚合视图生成完毕 {} 聚合组数 {}", filePath, jarAggSummaryMap.size());
            }
            return true;
        } catch (Exception e) {
            logger.error("写预降噪与预降级单元汇总文件失败 {} ", filePath, e);
            return false;
        }
    }

    // 需人工确认单元按 涉及jar×缺失根包 聚合（B3双视图：批量降噪用，同一jar的探测类聚成一组）
    private Map<String, JarAggSummary> aggregateConfirmUnitsByJar(List<DecisionUnit> confirmUnits) {
        Map<String, JarAggSummary> jarAggSummaryMap = new LinkedHashMap<>();
        if (JavaCG2Util.isCollectionEmpty(confirmUnits)) {
            return jarAggSummaryMap;
        }
        for (DecisionUnit unit : confirmUnits) {
            if (JavaCG2Util.isCollectionEmpty(unit.jarFileNames)) {
                // 无jar信息的单元跳过（正常不会出现）
                continue;
            }
            for (String jarFileName : unit.jarFileNames) {
                if (StringUtils.isBlank(jarFileName)) {
                    continue;
                }
                String key = jarFileName + "|" + unit.missingRoot;
                JarAggSummary summary = jarAggSummaryMap.computeIfAbsent(key,
                        k -> new JarAggSummary(jarFileName, unit.missingRoot));
                summary.unitNum++;
                summary.count += unit.count;
                summary.distinctEeClasses.addAll(unit.distinctEeClasses);
                summary.entryClasses.add(unit.entryClass);
            }
        }
        // 按记录数倒序（优先展示降噪收益最大的jar聚合）
        List<JarAggSummary> sortedList = new ArrayList<>(jarAggSummaryMap.values());
        sortedList.sort(Comparator.comparingInt((JarAggSummary s) -> s.count).reversed());
        Map<String, JarAggSummary> sortedMap = new LinkedHashMap<>();
        for (JarAggSummary summary : sortedList) {
            sortedMap.put(summary.jarFileName + "|" + summary.missingRoot, summary);
        }
        return sortedMap;
    }

    // 生成决策单元的建议定级（预填，供人工参考，可改判）
    // 批量查询决策单元顶层入口类的jar归属（一次查询；查询失败时返回空Map，调用方按UNKNOWN处理）
    private Map<String, JarKindEnum> genEntryClassKindMap(List<DecisionUnit> unitList) {
        try {
            List<String> entryClassList = new ArrayList<>(unitList.size());
            for (DecisionUnit unit : unitList) {
                entryClassList.add(unit.entryClass);
            }
            return classDataProvider.queryClassJarKindList(entryClassList);
        } catch (Exception e) {
            logger.error("查询入口类jar归属失败，归属列将显示为未知 ", e);
            return new HashMap<>(0);
        }
    }

    private String chooseSuggestedVerdict(DecisionUnit unit, JarKindEnum entryClassKind) {
        if (entryClassKind == JarKindEnum.LIB_JAR) {
            // 顶层入口类属lib jar（同组织包名撞项目前缀的组织内部组件）：类级链证据强度降级，建议方法级深挖确认
            return "B?（入口类属lib jar，链证据强度降级，建议方法级深挖确认）";
        }
        if (unit.conditionalCount >= unit.count) {
            return "B（全部记录带@ConditionalOnClass，条件装配可预期）";
        }
        if (CompatibilityPriorityEnum.P1.getCode().equals(unit.priority)) {
            return "A（关键注解缺失，重点确认）";
        }
        if (CompatibilityPriorityEnum.P0.getCode().equals(unit.priority)) {
            return "A?（高危规则命中，需确认触发路径）";
        }
        // A2引用位置判定（判据来自解析数据而非库知识）：
        if (unit.hasLinkPosition()) {
            // 超类/接口位置缺失：类加载（链接）期即NoClassDefFoundError，必现，修复排序第一
            return "A?（含链接期引用(超类/接口)：类加载即失败必现，修复排序第一）";
        }
        if (unit.isAllAnnotationReference()) {
            // 注解位置缺失：JVM加载期静默丢弃注解，不抛异常，但可能行为静默变化（框架反射读取失效，如@PostConstruct不执行）
            return "C?（注解引用缺失：JVM加载期静默丢弃，确认注解是否被框架消费）";
        }
        if (unit.conditionalCount > 0) {
            return "B?（部分记录带条件装配，抽查）";
        }
        return "";
    }

    @Override
    protected boolean needGenerateExcel() {
        return true;
    }

    // 写链空记录按包汇总文件
    private boolean writeEmptyChainDigestFile(String resultDirPath, Map<String, EmptyChainPackageSummary> emptyChainSummaryMap) {
        String filePath = resultDirPath + File.separator + EMPTY_CHAIN_DIGEST_FILE_NAME;
        List<EmptyChainPackageSummary> sortedSummaries = new ArrayList<>(emptyChainSummaryMap.values());
        sortedSummaries.sort(Comparator.comparingInt((EmptyChainPackageSummary s) -> s.count).reversed());

        try (BufferedWriter writer = JavaCG2FileUtil.genBufferedWriter(filePath)) {
            writer.write("记录数\t优先级\t缺失类根包\t去重缺失类数\t涉及jar\t示例缺失类" + JavaCG2Constants.NEW_LINE);
            for (EmptyChainPackageSummary summary : sortedSummaries) {
                writer.write(summary.count + JavaCG2Constants.FLAG_TAB +
                        summary.priority + JavaCG2Constants.FLAG_TAB +
                        summary.missingRoot + JavaCG2Constants.FLAG_TAB +
                        summary.distinctEeClasses.size() + JavaCG2Constants.FLAG_TAB +
                        StringUtils.join(summary.jarFileNames, "，") + JavaCG2Constants.FLAG_TAB +
                        summary.sampleEeClass + JavaCG2Constants.NEW_LINE);
            }
            logger.info("链空记录按包汇总文件生成完毕 {} 包数 {}", filePath, sortedSummaries.size());
            return true;
        } catch (Exception e) {
            logger.error("写链空记录按包汇总文件失败 {} ", filePath, e);
            return false;
        }
    }

    // 确定兼容性检查结果目录：优先使用外部指定，否则自动探测当前目录下最新的 _jacg_o_jcc/_时间戳 目录
    private String chooseResultDirPath() {
        if (StringUtils.isNotBlank(jccOutputDirPath)) {
            File dir = new File(jccOutputDirPath);
            if (!dir.isDirectory()) {
                logger.error("指定的兼容性检查结果目录不存在 {}", jccOutputDirPath);
                return null;
            }
            return dir.getAbsolutePath();
        }

        File jccRootDir = new File(JACGConstants.DIR_OUTPUT_JAR_COMPATIBILITY);
        File[] subDirs = jccRootDir.listFiles(File::isDirectory);
        if (subDirs == null || subDirs.length == 0) {
            logger.error("未指定兼容性检查结果目录，且当前目录下未找到 {} 输出目录，请先执行兼容性检查或指定结果目录 {}",
                    JACGConstants.DIR_OUTPUT_JAR_COMPATIBILITY, JavaCG2FileUtil.getCanonicalPath(jccRootDir));
            return null;
        }
        // 目录名含时间戳，按名称倒序取最新
        Arrays.sort(subDirs, Comparator.comparing(File::getName).reversed());
        return subDirs[0].getAbsolutePath();
    }

    // 按优先级收集结果文件：优先新版"全量"单文件（含全部记录，优先级在最后一列；链空的降级抽查记录只在该文件中），
    // 其次"需人工核实"文件（只含有正向信号的记录），再次 _P0~_P3 拆分文件，最后回退旧版单文件
    private Map<String, File> chooseResultFiles(String resultDirPath) {
        Map<String, File> priorityFileMap = new LinkedHashMap<>();

        // 新版：全量文件（混合优先级，行内含优先级列）
        File fullFile = new File(resultDirPath, RunnerJarCompatibilityCheckFast.FILE_NAME_ALL);
        if (fullFile.isFile()) {
            logger.info("使用全量结果文件 {}", fullFile.getName());
            priorityFileMap.put("MIXED", fullFile);
            return priorityFileMap;
        }

        // 新版：需人工核实文件（混合优先级，行内含优先级列）
        File reviewFile = new File(resultDirPath, RunnerJarCompatibilityCheckFast.FILE_NAME_REVIEW);
        if (reviewFile.isFile()) {
            logger.info("使用需人工核实结果文件 {}", reviewFile.getName());
            priorityFileMap.put("MIXED", reviewFile);
            return priorityFileMap;
        }

        // 按优先级拆分的文件
        for (CompatibilityPriorityEnum priority : CompatibilityPriorityEnum.values()) {
            if (CompatibilityPriorityEnum.FILTERED == priority) {
                continue;
            }
            String fileName = StringUtils.substringBeforeLast(RunnerJarCompatibilityCheckFast.FILE_NAME, JavaCG2Constants.EXT_MD)
                    + "_" + priority.getCode() + JavaCG2Constants.EXT_MD;
            File file = new File(resultDirPath, fileName);
            if (file.isFile()) {
                priorityFileMap.put(priority.getCode(), file);
            }
        }
        if (!priorityFileMap.isEmpty()) {
            return priorityFileMap;
        }

        // 回退：旧版单文件（无优先级拆分，无依赖链列）
        File legacyFile = new File(resultDirPath, RunnerJarCompatibilityCheckFast.FILE_NAME);
        if (legacyFile.isFile()) {
            logger.info("未找到按优先级拆分的结果文件，使用旧版单文件 {}", legacyFile.getName());
            priorityFileMap.put("ALL", legacyFile);
        }
        return priorityFileMap;
    }

    @Override
    protected boolean checkH2DbFile() {
        // 不需要检查H2数据库文件
        return true;
    }

    @Override
    protected boolean handleDb() {
        // 生成AI分析包的取证列（链节点jar归属、被引用面等）需要访问主库
        return true;
    }

    // 各优先级统计
    static class PriorityStat {
        int total;
        int chainNonEmptyCount;
        int chainEmptyCount;
        int conditionalCount;
        final Set<String> distinctEeClasses = new HashSet<>();
    }

    // 决策单元（链非空）
    static class DecisionUnit {
        final String priority;
        final String entryClass;
        final String missingRoot;
        final String sampleChain;
        int count;
        // 带@ConditionalOnClass注解的记录数
        int conditionalCount;
        // 带@ConditionalOnClass注解的属性值（去重）
        final Set<String> conditionalValues = new LinkedHashSet<>();
        final Set<String> distinctEeClasses = new LinkedHashSet<>();
        final Set<String> jarFileNames = new LinkedHashSet<>();
        // 直接引用方归属计数（应用jar/lib jar/未知）
        final Map<String, Integer> directReferrerKindCountMap = new LinkedHashMap<>();
        // 直接引用方为应用jar的次数
        int directProjectRefCount;
        // 升级前基线比对（2026-11-14）：旧包有、新包无的记录数/历史遗留记录数
        boolean baselineCompared;
        int removedInUpgradeCount;
        int preExistingCount;
        // JDK 类不参与旧包基线比对的记录数（存在性由目标环境库判定）
        int jdkBaselineNotApplicableCount;
        // 升级删除的缺失类（去重）
        final Set<String> removedInUpgradeClasses = new LinkedHashSet<>();

        // 升级前存在性文本（未启用基线时为空）
        String genBaselineStatus() {
            if (!baselineCompared) {
                return "";
            }
            if (removedInUpgradeCount > 0) {
                String status = preExistingCount > 0
                        ? "混合（升级删除" + removedInUpgradeCount + "/历史" + preExistingCount + "）"
                        : "旧包有（升级删除）";
                return jdkBaselineNotApplicableCount > 0 ? status + "（含JDK类）" : status;
            }
            if (preExistingCount > 0) {
                String status = "旧包也无（历史遗留，非本次升级引入）";
                return jdkBaselineNotApplicableCount > 0 ? status + "（含JDK类）" : status;
            }
            return jdkBaselineNotApplicableCount > 0 ? "JDK 类（基线不适用）" : "";
        }
        // A2引用位置集合（单元内全部记录的引用位置去重：supertype/field_type/method_signature/annotation/method_body）
        final Set<String> positionSet = new LinkedHashSet<>();
        // T8：注解引用的使用点样本（[jar路径, jar内class路径, 缺失注解类名]），最多50条
        final List<String[]> annotationUsageList = new ArrayList<>();
        // 预降噪/预降级判定（null：需人工确认；非空：E-噪音类别 或 D-条件装配可预期）
        String noiseVerdict;

        // 是否含链接期引用（超类/接口位置：类加载即失败，必现，修复排序第一）
        boolean hasLinkPosition() {
            return positionSet.contains(ClassReferencePositionEnum.CRPE_SUPERTYPE.getPosition());
        }

        // 是否全部记录为注解引用（注解缺失：JVM加载期静默丢弃，可能行为静默变化）
        boolean isAllAnnotationReference() {
            return !positionSet.isEmpty() && positionSet.size() == 1
                    && positionSet.contains(ClassReferencePositionEnum.CRPE_ANNOTATION.getPosition());
        }

        // 生成引用位置汇总文本（判定依据展示用）
        String genPositionText() {
            return positionSet.isEmpty() ? "" : StringUtils.join(positionSet, ",");
        }

        // 生成直接引用方归属文本（应用jar:3，lib jar:5）
        String genDirectReferrerKindText() {
            if (directReferrerKindCountMap.isEmpty()) {
                return "";
            }
            List<String> list = new ArrayList<>();
            for (Map.Entry<String, Integer> entry : directReferrerKindCountMap.entrySet()) {
                list.add(entry.getKey() + ":" + entry.getValue());
            }
            return StringUtils.join(list, "，");
        }

        // T8：注解可见性（RUNTIME/CLASS/混合/未识别；非注解单元为空）
        String genAnnotationVisibility() {
            if (annotationUsageList.isEmpty()) {
                return "";
            }
            Set<String> visibilitySet = new LinkedHashSet<>();
            for (String[] usage : annotationUsageList) {
                String visibility = AnnotationVisibilityResolver.resolve(usage[0], usage[1], usage[2]);
                if (visibility != null) {
                    visibilitySet.add(visibility);
                }
                if (visibilitySet.size() > 1) {
                    break;
                }
            }
            if (visibilitySet.isEmpty()) {
                return AnnotationVisibilityResolver.VISIBILITY_UNKNOWN;
            }
            if (visibilitySet.size() > 1) {
                return AnnotationVisibilityResolver.VISIBILITY_MIXED;
            }
            return visibilitySet.iterator().next();
        }

        // T14：声明式SPI/自动配置登记情况（已登记数/缺失类总数）
        String genDeclarationInfo(Set<String> declaredClassSet) {
            if (declaredClassSet == null || declaredClassSet.isEmpty() || distinctEeClasses.isEmpty()) {
                return "";
            }
            int declaredCount = 0;
            for (String eeClassName : distinctEeClasses) {
                if (declaredClassSet.contains(eeClassName)) {
                    declaredCount++;
                }
            }
            return declaredCount + "/" + distinctEeClasses.size() + (declaredCount > 0 ? "（已登记）" : "（未登记）");
        }

        private DecisionUnit(String priority, String entryClass, String missingRoot, String sampleChain) {
            this.priority = priority;
            this.entryClass = entryClass;
            this.missingRoot = missingRoot;
            this.sampleChain = sampleChain;
        }
    }

    // 需人工确认单元按 涉及jar×缺失根包 的聚合结果（B3双视图：按jar聚合，供批量降噪）
    private static class JarAggSummary {
        // 涉及jar文件名
        private final String jarFileName;
        // 缺失根包
        private final String missingRoot;
        // 聚合的决策单元数
        private int unitNum;
        // 聚合的记录数
        private int count;
        // 去重缺失类集合
        private final Set<String> distinctEeClasses = new LinkedHashSet<>();
        // 顶层入口类集合
        private final Set<String> entryClasses = new LinkedHashSet<>();

        private JarAggSummary(String jarFileName, String missingRoot) {
            this.jarFileName = jarFileName;
            this.missingRoot = missingRoot;
        }
    }

    // 链空记录按包汇总
    private static class EmptyChainPackageSummary {
        private final String priority;
        private final String missingRoot;
        private final String sampleEeClass;
        private int count;
        private final Set<String> distinctEeClasses = new LinkedHashSet<>();
        private final Set<String> jarFileNames = new LinkedHashSet<>();

        private EmptyChainPackageSummary(String priority, String missingRoot, String sampleEeClass) {
            this.priority = priority;
            this.missingRoot = missingRoot;
            this.sampleEeClass = sampleEeClass;
        }
    }
}
