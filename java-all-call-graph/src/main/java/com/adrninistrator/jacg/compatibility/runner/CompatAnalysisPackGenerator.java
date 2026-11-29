package com.adrninistrator.jacg.compatibility.runner;

import com.adrninistrator.jacg.compatibility.ComponentAttributionUtil;
import com.adrninistrator.jacg.compatibility.JarKindEnum;
import com.adrninistrator.jacg.compatibility.handler.CompatibilityEvidenceHandler;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.conf.enums.ConfigDbKeyEnum;
import com.adrninistrator.jacg.conf.enums.OtherConfigFileUseListEnum;
import com.adrninistrator.jacg.dboper.DbInitializer;
import com.adrninistrator.jacg.dboper.DbOperWrapper;
import com.adrninistrator.jacg.dto.compatibility.ClassJarInfo;
import com.adrninistrator.jacg.writer.WriterSupportHeader;
import com.adrninistrator.javacg2.common.JavaCG2Constants;
import com.adrninistrator.javacg2.util.JavaCG2FileUtil;
import com.adrninistrator.javacg2.util.JavaCG2Util;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.BufferedWriter;
import java.io.File;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.HashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * @author adrninistrator
 * @date 2026/8/16
 * @description: 兼容性检查 AI 分析包生成器（并入 RunnerJarCompatibilityCheckTriage 调用）
 * 在检查结果目录生成两个文件，AI 读文件即可完成研判，不用逐条查 SQL：
 * - 0.分析总览.md：分层统计 + 决策单元计数 + 文件清单与读法（AI 的第一眼）
 * - 2.决策单元_带预取证.md：每决策单元一行，预先把取证证据算好成列
 *   （守护判定/链节点jar归属/目标环境存在性/被引用面），明细仍可 grep 原始结果文件下钻
 */
public class CompatAnalysisPackGenerator {
    private static final Logger logger = LoggerFactory.getLogger(CompatAnalysisPackGenerator.class);

    // 分析总览文件名（AI 的第一眼）
    public static final String OVERVIEW_FILE_NAME = "0.分析总览.md";

    // 决策单元带预取证文件名（AI 的主工作台，TSV 格式，可转 Excel）
    public static final String PACK_FILE_NAME = "2.决策单元_带预取证.md";

    // 决策单元带预取证表头
    public static final String[] PACK_HEADER_ARRAY = new String[]{
            "记录数", "优先级", "顶层入口类", "入口类归属", "组件归属", "缺失根包", "去重缺失类数", "涉及jar",
            // 2026-10-23 T14/T8：声明式SPI/自动配置登记情况；注解缺失的保留期（RUNTIME/CLASS）
            "声明登记", "注解可见性",
            // A2引用位置（supertype=链接期失败 annotation=注解静默丢弃 method_body/field_type/method_signature=执行期条件触发）
            "引用位置", "守护判定", "链节点jar归属", "目标环境存在性", "被引用面", "项目类引用面",
            // 2026-10-19新增：自动可达性判定（compat.auto.deep.dive启用时填充；可达→A级，与人工确认清单同列同值）
            "可达性判定(自动)", "疑似噪音类别", "样例链", "明细定位",
            // 直接引用方归属（与入口类归属区分）
            "直接引用方归属", "项目类直接引用次数",
            // 升级前全量包基线比对（compat.baseline.dir 启用时）
            "升级前存在性", "升级删除类数"
    };

    private final ConfigureWrapper configureWrapper;
    private final com.adrninistrator.jacg.compatibility.handler.CompatClassDataProvider classDataProvider;

    public CompatAnalysisPackGenerator(ConfigureWrapper configureWrapper, DbOperWrapper dbOperWrapper) {
        this(configureWrapper, new com.adrninistrator.jacg.compatibility.handler.DbCompatClassDataProvider(dbOperWrapper));
    }

    public CompatAnalysisPackGenerator(ConfigureWrapper configureWrapper,
                                       com.adrninistrator.jacg.compatibility.handler.CompatClassDataProvider classDataProvider) {
        this.configureWrapper = configureWrapper;
        this.classDataProvider = classDataProvider;
        this.organizationPackagePrefixList = configureWrapper.getOtherConfigList(OtherConfigFileUseListEnum.OCFULE_COMPATIBILITY_ORGANIZATION_PACKAGE_PREFIX);
    }

    /**
     * 生成分析包（总览 + 决策单元带预取证两个文件）
     *
     * @param resultDirPath    检查结果目录
     * @param priorityStatMap  各优先级统计（Triage 已聚合）
     * @param decisionUnitMap  决策单元（Triage 已聚合，key: 优先级|顶层入口类|缺失根包）
     * @return true: 成功
     */
    public boolean write(String resultDirPath, Map<String, RunnerJarCompatibilityCheckTriage.PriorityStat> priorityStatMap,
                         Map<String, RunnerJarCompatibilityCheckTriage.DecisionUnit> decisionUnitMap) {
        return write(resultDirPath, priorityStatMap, decisionUnitMap, null);
    }

    /*
        2026-10-19新增：带自动可达性判定结果的生成（分析包每单元行增加"可达性判定(自动)"列）
        AI 以本文件为主工作台逐行研判，判定结论必须出现在这里——否则可达单元会在 AI 汇总最终需关注内容时被漏掉
        （此前判定只在人工确认清单，分析包无此信息）
     */
    public boolean write(String resultDirPath, Map<String, RunnerJarCompatibilityCheckTriage.PriorityStat> priorityStatMap,
                         Map<String, RunnerJarCompatibilityCheckTriage.DecisionUnit> decisionUnitMap,
                         Map<String, String> reachabilityVerdictMap) {
        return write(resultDirPath, priorityStatMap, decisionUnitMap, reachabilityVerdictMap, java.util.Collections.emptySet());
    }

    /*
        2026-10-23 T14/T8：带声明式SPI/自动配置登记集合的生成（每单元增加"声明登记"与"注解可见性"列）
     */
    public boolean write(String resultDirPath, Map<String, RunnerJarCompatibilityCheckTriage.PriorityStat> priorityStatMap,
                         Map<String, RunnerJarCompatibilityCheckTriage.DecisionUnit> decisionUnitMap,
                         Map<String, String> reachabilityVerdictMap, Set<String> declaredClassSet) {
        // 创建环境库访问对象（未配置时为空，存在性列输出"未配置环境库"）
        List<EnvDbInfo> envDbInfoList = genEnvDbInfoList();
        try {
            if (!writeOverviewFile(resultDirPath, priorityStatMap, decisionUnitMap, envDbInfoList, reachabilityVerdictMap)) {
                return false;
            }
            return writePackFile(resultDirPath, decisionUnitMap, envDbInfoList, reachabilityVerdictMap, declaredClassSet);
        } finally {
            closeEnvDbs(envDbInfoList);
        }
    }

    // 写 0.分析总览.md
    private boolean writeOverviewFile(String resultDirPath, Map<String, RunnerJarCompatibilityCheckTriage.PriorityStat> priorityStatMap,
                                      Map<String, RunnerJarCompatibilityCheckTriage.DecisionUnit> decisionUnitMap,
                                      List<EnvDbInfo> envDbInfoList, Map<String, String> reachabilityVerdictMap) {
        String filePath = resultDirPath + File.separator + OVERVIEW_FILE_NAME;
        try (BufferedWriter writer = JavaCG2FileUtil.genBufferedWriter(filePath)) {
            StringBuilder sb = new StringBuilder(4096);
            sb.append("# 兼容性检查分析总览\n\n");
            sb.append("> 由 ").append(getClass().getSimpleName()).append(" 生成。AI 研判读法：先读本文件 → 再看 `")
                    .append(PACK_FILE_NAME).append("`（决策单元带预取证）→ 需要明细时 grep 原始结果文件。\n\n");
            sb.append("- 结果目录：`").append(resultDirPath).append("`\n");
            if (!envDbInfoList.isEmpty()) {
                sb.append("- 环境库：").append(StringUtils.join(envDbInfoList.stream().map(e -> e.name).distinct().toArray(), "，")).append("\n");
            } else {
                sb.append("- 环境库：未配置（决策单元文件的“目标环境存在性”列不可用）\n");
            }
            sb.append("\n## 1. 分层统计\n\n");
            sb.append("|优先级|总记录数|链非空|链空|带@ConditionalOnClass|去重缺失类数|\n");
            sb.append("|---|---|---|---|---|---|\n");
            int totalAll = 0;
            int chainNonEmptyAll = 0;
            Set<String> allEeClasses = new LinkedHashSet<>();
            for (Map.Entry<String, RunnerJarCompatibilityCheckTriage.PriorityStat> entry : priorityStatMap.entrySet()) {
                RunnerJarCompatibilityCheckTriage.PriorityStat stat = entry.getValue();
                sb.append("|").append(entry.getKey()).append("|").append(stat.total).append("|").append(stat.chainNonEmptyCount)
                        .append("|").append(stat.chainEmptyCount).append("|").append(stat.conditionalCount)
                        .append("|").append(stat.distinctEeClasses.size()).append("|\n");
                totalAll += stat.total;
                chainNonEmptyAll += stat.chainNonEmptyCount;
                allEeClasses.addAll(stat.distinctEeClasses);
            }
            sb.append("|合计|").append(totalAll).append("|").append(chainNonEmptyAll).append("|").append(totalAll - chainNonEmptyAll)
                    .append("|-|-|").append(allEeClasses.size()).append("|\n\n");

            // 需人工确认单元按入口类归属拆分计数（应用jar入口=链证据可信；lib jar入口=链证据强度降级）
            String needConfirmKindInfo = genNeedConfirmKindInfo(decisionUnitMap);
            long needConfirmNum = decisionUnitMap.values().stream().filter(u -> u.noiseVerdict == null).count();
            sb.append("## 2. 决策单元\n\n共 ").append(decisionUnitMap.size())
                    .append(" 组（链非空记录按 顶层入口类 × 缺失根包 聚合），其中**需人工确认 ").append(needConfirmNum)
                    .append(" 组**").append(needConfirmKindInfo)
                    .append("，预降噪/预降级 ").append(decisionUnitMap.size() - needConfirmNum)
                    .append(" 组（见 `").append(RunnerJarCompatibilityCheckTriage.PRE_REDUCED_SUMMARY_FILE_NAME).append("`），明细见 `").append(PACK_FILE_NAME).append("`。\n\n");

            sb.append("## 3. 文件清单与读法\n\n");
            sb.append("|文件|用途|读法|\n|---|---|---|\n");
            sb.append("|").append(OVERVIEW_FILE_NAME).append("|本文件，总览|先读|\n");
            sb.append("|").append(PACK_FILE_NAME)
                    .append(reachabilityVerdictMap == null ? "|决策单元+预取证证据，主工作台" : "|决策单元+预取证证据，主工作台（含\"可达性判定(自动)\"列，与人工确认清单同口径）")
                    .append("|逐行研判|\n");
            sb.append("|1.被引用的不存在的类信息_人工复核.md|链非空记录明细|按“明细定位”列 grep|\n");
            sb.append("|4.人工确认清单.md|需人工确认的决策单元（已剔除噪音/条件装配单元；compat.auto.deep.dive启用时含\"可达性判定(自动)\"列——可达→A优先确认、静态不可达→C可降级，完整明细见focused_db_report.md）|逐行确认|\n");
            sb.append("|5.预降噪与预降级单元汇总.md|命中噪音规则或全部条件装配的单元|抽查即可，不需逐组确认|\n");
            sb.append("|1.被引用的不存在的类信息_链空汇总.md / 3.链空记录按包汇总.tsv|链空降级记录|复查降级是否误伤时看|\n");
            sb.append("|1.被引用的不存在的类信息_全量.md|全部记录|不要整读，按需 grep|\n");
            sb.append("|findings.json|机器可读结果汇总（level/category/ownerClass/member/evidence）|可先用 compat_gate.py 人工读取；ABI_BREAK 不受零调用方降级|\n");
            sb.append("|b.2.被调用方法存在问题_人工复核.md / c.2.被使用字段存在问题.md|方法/字段级真实信号|逐条研判；无主库与完整主库模式均含“终点类型/终点方法/终点依据/路径深度/路径”列|\n");
            sb.append("|10.二进制契约不兼容.md|项目类结构性不兼容（未实现抽象方法/final 类型/class-interface 类型变化）|仅存在时读；链接期风险提示，不直接改 A/B/C|\n\n");
            sb.append("**铁律**：链空≠安全（SPI/反射/组件扫描不走静态引用）；链非空≠触发（可能有条件分支/守护）。\n");
            sb.append("定级置信三档：confirmed / suspected / needs-runtime-check（SPI、反射、配置中心动态开关给不了静态结论时显式标记，不硬判）。\n\n");

            /*
                2026-10-19新增：清单阅读规则（AI 汇总最终需关注内容时必须遵守）
                背景：可达单元可能记录数很少、建议定级(预填)为空、优先级仅为P2B——按优先级/预填/记录数筛选会把真实可达的风险漏掉
             */
            sb.append("## 4. 优先级判定规则（AI 汇总最终需关注内容时必须遵守）\n\n");
            sb.append("1. `可达性判定(自动)`列优先于优先级、建议定级(预填)与记录数：值为 可达(框架入口)→A / 可达(应用路径)→A/B / 关键注解缺失→A 的行，");
            sb.append("无论优先级多低、记录数多少（**含建议定级为空的行**），一律列入 A 级需关注清单\n");
            sb.append("2. `建议定级(预填)`为空 ≠ 低风险：P2B 单元的风险分界是链可达性而非优先级；未启用自动判定（该列为空）时，");
            sb.append("对预填为空的 P2B 行需人工深挖（逐跳查证）后再下结论，不可直接丢弃\n");
            sb.append("3. `静态不可达→C` 可降级（零调用方死代码或反射/SPI可达）；`静态证据不足` 需人工补判，完整明细见 focused_db_report.md\n\n");

            writer.write(sb.toString());
            logger.info("分析总览生成完毕 {}", filePath);
            return true;
        } catch (Exception e) {
            logger.error("写分析总览失败 {} ", filePath, e);
            return false;
        }
    }

    // 写 2.决策单元_带预取证.md（TSV，每决策单元一行）
    private boolean writePackFile(String resultDirPath, Map<String, RunnerJarCompatibilityCheckTriage.DecisionUnit> decisionUnitMap,
                                  List<EnvDbInfo> envDbInfoList, Map<String, String> reachabilityVerdictMap,
                                  Set<String> declaredClassSet) {
        String filePath = resultDirPath + File.separator + PACK_FILE_NAME;
        List<RunnerJarCompatibilityCheckTriage.DecisionUnit> sortedUnits = new ArrayList<>(decisionUnitMap.values());
        sortedUnits.sort(Comparator.comparingInt((RunnerJarCompatibilityCheckTriage.DecisionUnit u) -> u.count).reversed());

        try (WriterSupportHeader writer = new WriterSupportHeader(filePath, StringUtils.join(PACK_HEADER_ARRAY, JavaCG2Constants.FLAG_TAB))) {
            // 一次批量查询全部单元顶层入口类的jar归属（应用jar/lib jar/未知）
            Map<String, JarKindEnum> entryClassKindMap = queryEntryClassKindMap(sortedUnits);

            for (RunnerJarCompatibilityCheckTriage.DecisionUnit unit : sortedUnits) {
                // 入口类归属（应用jar/lib jar/未知）
                String entryClassKind = entryClassKindMap.getOrDefault(unit.entryClass, JarKindEnum.UNKNOWN).getKindName();
                // 组件归属（2026-10-23 T7：应用代码/组织内部组件/第三方框架/未知）
                String componentKind = genComponentKind(entryClassKindMap.getOrDefault(unit.entryClass, JarKindEnum.UNKNOWN), unit.entryClass);
                // 守护判定：条件装配 x/y 条 + 条件值
                String guardInfo = genGuardInfo(unit);
                // 链节点jar归属
                String chainJarOwnership = genChainJarOwnership(unit);
                // 目标环境存在性（按单元缺失类逐个精确核对，走索引，避免 LIKE 全表扫描）
                String envExistence = queryEnvExistence(unit, envDbInfoList);
                // 被引用面（按单元缺失类唯一类名精确统计，走索引，避免 LIKE 全表扫描）
                long referencedNum = countUnitReferencedNum(unit);

                // 项目类引用面：项目类对该单元缺失类所在根包的直接引用数（>0 代表项目真在用该组件，重点研判；0 为纯库内部引用）
                String projectReferenceInfo = genProjectReferenceInfo(unit);
                // 自动可达性判定（compat.auto.deep.dive启用时；值与人工确认清单同口径的紧凑文本，未判定/未启用为空）
                String reachabilityVerdict = reachabilityVerdictMap == null ? ""
                        : reachabilityVerdictMap.getOrDefault(unit.priority + "|" + unit.entryClass + "|" + unit.missingRoot, "");

                writer.writeDataInLine(String.valueOf(unit.count),
                        unit.priority,
                        unit.entryClass,
                        entryClassKind,
                        componentKind,
                        unit.missingRoot,
                        String.valueOf(unit.distinctEeClasses.size()),
                        StringUtils.join(unit.jarFileNames, "，"),
                        unit.genDeclarationInfo(declaredClassSet),
                        unit.genAnnotationVisibility(),
                        // A2引用位置（判据来自解析数据：含supertype=链接期必现，仅annotation=JVM静默丢弃注解）
                        unit.genPositionText(),
                        guardInfo,
                        chainJarOwnership,
                        envExistence,
                        String.valueOf(referencedNum),
                        projectReferenceInfo,
                        reachabilityVerdict,
                        unit.noiseVerdict == null ? "" : unit.noiseVerdict,
                        unit.sampleChain,
                        unit.missingRoot,
                        unit.genDirectReferrerKindText(),
                        String.valueOf(unit.directProjectRefCount),
                        unit.genBaselineStatus(),
                        String.valueOf(unit.removedInUpgradeClasses.size()));
            }
            logger.info("决策单元带预取证文件生成完毕 {} 条数 {}", filePath, sortedUnits.size());
            return true;
        } catch (Exception e) {
            logger.error("写决策单元带预取证文件失败 {} ", filePath, e);
            return false;
        }
    }

    // 批量查询决策单元顶层入口类的jar归属（一次查询，全部单元共享；查询失败时返回空Map，归属显示为"未知"）
    private Map<String, JarKindEnum> queryEntryClassKindMap(List<RunnerJarCompatibilityCheckTriage.DecisionUnit> sortedUnits) {
        try {
            List<String> entryClassList = new ArrayList<>(sortedUnits.size());
            for (RunnerJarCompatibilityCheckTriage.DecisionUnit unit : sortedUnits) {
                entryClassList.add(unit.entryClass);
            }
            return classDataProvider.queryClassJarKindList(entryClassList);
        } catch (Exception e) {
            logger.error("查询入口类jar归属失败，归属列将显示为未知 ", e);
            return new HashMap<>(0);
        }
    }

    // 生成需人工确认单元按入口类归属拆分的计数信息（追加在总览"需人工确认 X 组**"之后）
    private String genNeedConfirmKindInfo(Map<String, RunnerJarCompatibilityCheckTriage.DecisionUnit> decisionUnitMap) {
        try {
            List<RunnerJarCompatibilityCheckTriage.DecisionUnit> needConfirmUnits = new ArrayList<>();
            for (RunnerJarCompatibilityCheckTriage.DecisionUnit unit : decisionUnitMap.values()) {
                if (unit.noiseVerdict == null) {
                    needConfirmUnits.add(unit);
                }
            }
            if (needConfirmUnits.isEmpty()) {
                return "";
            }
            Map<String, JarKindEnum> kindMap = queryEntryClassKindMap(needConfirmUnits);
            int appJarNum = 0;
            int libJarNum = 0;
            int unknownNum = 0;
            for (RunnerJarCompatibilityCheckTriage.DecisionUnit unit : needConfirmUnits) {
                JarKindEnum kind = kindMap.getOrDefault(unit.entryClass, JarKindEnum.UNKNOWN);
                switch (kind) {
                    case APP_JAR:
                        appJarNum++;
                        break;
                    case LIB_JAR:
                        libJarNum++;
                        break;
                    default:
                        unknownNum++;
                        break;
                }
            }
            // 输出形如：，（入口类属应用jar a 组 / lib jar b 组 / 未知 c 组）
            return "，（入口类属应用jar " + appJarNum + " 组 / lib jar " + libJarNum + " 组 / 未知 " + unknownNum + " 组）";
        } catch (Exception e) {
            logger.error("生成需人工确认单元入口类归属统计失败 ", e);
            return "";
        }
    }

    // 组织内部包名前缀列表（构造时读取一次；null 代表未配置）
    private final List<String> organizationPackagePrefixList;

    // 生成项目类引用面信息：项目类对缺失根包的直接引用计数
    // 组件归属（2026-10-23 T7）：应用代码/组织内部组件/第三方框架/未知
    // 规则：入口类在应用jar → 应用代码；入口类在lib jar且入口类名命中组织内部包前缀（同组织命名空间）→ 组织内部组件；其余lib jar → 第三方框架
    private String genComponentKind(JarKindEnum entryClassKind, String entryClass) {
        return ComponentAttributionUtil.genComponentKind(entryClassKind, entryClass, organizationPackagePrefixList);
    }

    private String genProjectReferenceInfo(RunnerJarCompatibilityCheckTriage.DecisionUnit unit) {
        if (organizationPackagePrefixList == null || organizationPackagePrefixList.isEmpty()) {
            return "未配置前缀";
        }
        long projectReferenceNum = 0L;
        for (String organizationPackagePrefix : organizationPackagePrefixList) {
            projectReferenceNum += classDataProvider.countClassReferences(organizationPackagePrefix + "%", unit.missingRoot + "%");
        }
        return "项目类引用 " + projectReferenceNum + " 次";
    }

    // 生成守护判定信息：条件装配 x/y 条（+条件值）
    private String genGuardInfo(RunnerJarCompatibilityCheckTriage.DecisionUnit unit) {
        StringBuilder sb = new StringBuilder();
        sb.append("条件装配 ").append(unit.conditionalCount).append("/").append(unit.count).append(" 条");
        if (!unit.conditionalValues.isEmpty()) {
            sb.append("（").append(StringUtils.join(unit.conditionalValues, "；")).append("）");
        }
        return sb.toString();
    }

    // 生成链节点jar归属（保序去重 jar 名 + 缺失标记）
    private String genChainJarOwnership(RunnerJarCompatibilityCheckTriage.DecisionUnit unit) {
        String[] nodes = unit.sampleChain.split(">");
        List<ClassJarInfo> jarInfoList = classDataProvider.queryClassJarInfoList(Arrays.asList(nodes));
        Set<String> jarNames = new LinkedHashSet<>();
        for (ClassJarInfo jarInfo : jarInfoList) {
            jarNames.add(jarInfo.getJarFileName() != null ? jarInfo.getJarFileName() : "?");
        }
        return StringUtils.join(jarNames, ">") + ">(缺失)";
    }

    // 统计决策单元的被引用面（缺失类唯一类名精确统计，走索引）
    private long countUnitReferencedNum(RunnerJarCompatibilityCheckTriage.DecisionUnit unit) {
        // 将缺失类完整类名解析为唯一类名（唯一类名是 class_reference.referenced_simple_class_name 的索引列）
        Set<String> referencedSimpleClassNames = new LinkedHashSet<>();
        for (String eeClassName : unit.distinctEeClasses) {
            referencedSimpleClassNames.add(classDataProvider.querySimpleClassName(eeClassName));
        }
        return classDataProvider.countReferencingClassesBySimpleClassNames(referencedSimpleClassNames);
    }

    // 查询缺失类在各环境库中的存在性（按单元去重缺失类逐个精确核对：存在数/总数 + 提供方）
    private String queryEnvExistence(RunnerJarCompatibilityCheckTriage.DecisionUnit unit, List<EnvDbInfo> envDbInfoList) {
        if (envDbInfoList.isEmpty()) {
            return "未配置环境库";
        }
        int totalEeNum = unit.distinctEeClasses.size();
        StringBuilder sb = new StringBuilder();
        for (EnvDbInfo envDbInfo : envDbInfoList) {
            if (sb.length() > 0) {
                sb.append("；");
            }
            sb.append(envDbInfo.name).append(":");
            long existNum = envDbInfo.evidenceHandler.countClassesExistByClassNames(unit.distinctEeClasses);
            if (existNum == 0L) {
                sb.append("不存在(0/").append(totalEeNum).append(")");
            } else {
                sb.append("存在 ").append(existNum).append("/").append(totalEeNum);
                // 提供方 jar（取第一个存在的类查 jar 归属）
                List<String> foundClassNames = envDbInfo.evidenceHandler.queryClassNamesExistByClassNames(unit.distinctEeClasses, 1);
                if (!foundClassNames.isEmpty()) {
                    List<ClassJarInfo> providerList = envDbInfo.evidenceHandler.queryClassJarInfoList(foundClassNames);
                    if (!providerList.isEmpty() && providerList.get(0).getJarFileName() != null) {
                        sb.append("，提供方 ").append(providerList.get(0).getJarFileName());
                    }
                }
            }
        }
        return sb.toString();
    }

    // 创建环境库访问对象列表（名称取库文件名，便于"jdk8:存在"式展示）
    private List<EnvDbInfo> genEnvDbInfoList() {
        List<String> otherH2DbFilePathList = configureWrapper.getOtherConfigList(OtherConfigFileUseListEnum.OCFULE_COMPATIBILITY_OTHER_H2_DB_PATH);
        List<EnvDbInfo> envDbInfoList = new ArrayList<>();
        if (JavaCG2Util.isCollectionEmpty(otherH2DbFilePathList)) {
            return envDbInfoList;
        }
        for (String h2DbFilePath : otherH2DbFilePathList) {
            ConfigureWrapper tmpConfigureWrapper = new ConfigureWrapper();
            // 环境库表名固定无后缀（生成时使用空 app.name）
            tmpConfigureWrapper.useEmptyAppNameH2Db();
            tmpConfigureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_H2_FILE_PATH, h2DbFilePath);
            // 访问环境库使用只读模式
            DbOperWrapper envDbOperWrapper = DbInitializer.genDbOperWrapper(tmpConfigureWrapper, false, true, this);
            envDbInfoList.add(new EnvDbInfo(genEnvDbName(h2DbFilePath), envDbOperWrapper));
        }
        return envDbInfoList;
    }

    // 从库文件路径取展示名（文件名，去扩展名）
    private String genEnvDbName(String h2DbFilePath) {
        String normalized = h2DbFilePath.replace('\\', '/');
        String fileName = StringUtils.substringAfterLast(normalized, "/");
        return StringUtils.substringBefore(fileName, JavaCG2Constants.FLAG_DOT);
    }

    // 关闭环境库数据源
    private void closeEnvDbs(List<EnvDbInfo> envDbInfoList) {
        for (EnvDbInfo envDbInfo : envDbInfoList) {
            envDbInfo.dbOperWrapper.getDbOperator().closeDs(this);
        }
    }

    // 环境库访问对象
    private static class EnvDbInfo {
        private final String name;
        private final DbOperWrapper dbOperWrapper;
        private final CompatibilityEvidenceHandler evidenceHandler;

        private EnvDbInfo(String name, DbOperWrapper dbOperWrapper) {
            this.name = name;
            this.dbOperWrapper = dbOperWrapper;
            this.evidenceHandler = new CompatibilityEvidenceHandler(dbOperWrapper);
        }
    }
}
