package com.adrninistrator.jacg.compatibility.result;

import com.adrninistrator.jacg.compatibility.runner.CompatAnalysisPackGenerator;
import com.adrninistrator.jacg.compatibility.runner.RunnerJarCompatibilityCheckFast;
import com.adrninistrator.jacg.compatibility.runner.RunnerJarCompatibilityCheckTriage;
import com.adrninistrator.javacg2.common.JavaCG2Constants;
import com.adrninistrator.javacg2.util.JavaCG2FileUtil;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.File;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.StandardCopyOption;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * 兼容性检查结果文件读取/回写工具（2026-11-17）
 * <p>
 * 从 jacg-server 下沉，统一供 MCP/CLI/CI 复用：
 * - 4.人工确认清单解析与可达性回写；
 * - 深挖单元解析（review/all/显式 key）；
 * - 结果目录 _jacg_used_config.md 口径读取；
 * - 全量结果涉及 jar 收集。
 *
 * @author adrninistrator
 * @date 2026/11/17
 */
public final class CompatResultFileUtil {

    private static final Logger logger = LoggerFactory.getLogger(CompatResultFileUtil.class);
    private static final String USED_CONFIG_FILE_NAME = "_jacg_used_config.md";

    private CompatResultFileUtil() {
    }

    /**
     * 把 focused 可达性判定回写到 4.人工确认清单.md
     */
    public static void writeReachabilityToChecklist(File resultDir, Map<String, String> verdictMap) {
        if (resultDir == null || verdictMap == null || verdictMap.isEmpty()) {
            return;
        }
        File checklistFile = new File(resultDir, RunnerJarCompatibilityCheckTriage.HUMAN_CHECKLIST_FILE_NAME);
        if (!checklistFile.isFile()) {
            logger.warn("未找到人工确认清单，跳过可达性回写: {}", checklistFile.getAbsolutePath());
            return;
        }
        List<String> lines = JavaCG2FileUtil.readFile2List(checklistFile.getAbsolutePath());
        if (lines.isEmpty()) {
            return;
        }
        String[] header = lines.get(0).split(JavaCG2Constants.FLAG_TAB, -1);
        int priorityIdx = CompatTableUtil.findColumn(header, "优先级");
        int entryIdx = CompatTableUtil.findColumn(header, "顶层入口类");
        int rootIdx = CompatTableUtil.findColumn(header, "缺失根包");
        int verdictIdx = CompatTableUtil.findColumn(header, "可达性判定(自动)");
        if (priorityIdx < 0 || entryIdx < 0 || rootIdx < 0 || verdictIdx < 0) {
            logger.warn("人工确认清单表头缺少必要列，跳过可达性回写: {}", checklistFile.getAbsolutePath());
            return;
        }
        List<String> newLines = new ArrayList<>(lines.size());
        newLines.add(lines.get(0));
        int updated = 0;
        int maxIdx = Math.max(verdictIdx, Math.max(priorityIdx, Math.max(entryIdx, rootIdx)));
        for (int i = 1; i < lines.size(); i++) {
            String[] columns = lines.get(i).split(JavaCG2Constants.FLAG_TAB, -1);
            if (columns.length <= maxIdx) {
                newLines.add(lines.get(i));
                continue;
            }
            String unitKey = columns[priorityIdx] + "|" + columns[entryIdx] + "|" + columns[rootIdx];
            String verdict = verdictMap.get(unitKey);
            if (verdict != null) {
                columns[verdictIdx] = RunnerJarCompatibilityCheckTriage.genCompactReachabilityVerdict(verdict);
                updated++;
            }
            newLines.add(StringUtils.join(columns, JavaCG2Constants.FLAG_TAB));
        }
        if (updated == 0) {
            return;
        }
        File tmpFile = new File(resultDir, checklistFile.getName() + ".tmp");
        try {
            Files.write(tmpFile.toPath(), newLines, StandardCharsets.UTF_8);
            Files.move(tmpFile.toPath(), checklistFile.toPath(), StandardCopyOption.REPLACE_EXISTING);
            logger.info("已回写人工确认清单可达性判定: file={}, 更新行数={}", checklistFile.getAbsolutePath(), updated);
        } catch (Exception e) {
            logger.warn("回写人工确认清单可达性判定失败: {}", checklistFile.getAbsolutePath(), e);
        }
    }

    /**
     * 读取人工确认清单：key=优先级|顶层入口类|缺失根包 → 行字段
     */
    public static Map<String, Map<String, String>> readChecklistMap(File resultDir) {
        Map<String, Map<String, String>> checklistMap = new HashMap<>();
        File checklistFile = new File(resultDir, RunnerJarCompatibilityCheckTriage.HUMAN_CHECKLIST_FILE_NAME);
        if (!checklistFile.isFile()) {
            return checklistMap;
        }
        List<String> headerList = null;
        for (String line : JavaCG2FileUtil.readFile2List(checklistFile.getAbsolutePath())) {
            String[] columns = line.split(JavaCG2Constants.FLAG_TAB, -1);
            if (headerList == null) {
                headerList = Arrays.asList(columns);
                continue;
            }
            Map<String, String> row = new HashMap<>();
            for (int i = 0; i < headerList.size() && i < columns.length; i++) {
                row.put(headerList.get(i), columns[i]);
            }
            String unitKey = row.getOrDefault("优先级", "") + "|" + row.getOrDefault("顶层入口类", "")
                    + "|" + row.getOrDefault("缺失根包", "");
            checklistMap.put(unitKey, row);
        }
        return checklistMap;
    }

    /**
     * 解析深挖单元列表：review/all 从分析包选择；或显式 优先级|顶层入口类|缺失根包
     */
    public static List<String> resolveDeepDiveUnits(File resultDir, List<String> deepDiveUnits) {
        List<String> unitKeyList = new ArrayList<>();
        boolean reviewScope = false;
        boolean allScope = false;
        for (String item : deepDiveUnits) {
            if (StringUtils.isBlank(item)) {
                continue;
            }
            String trimmed = item.trim();
            if ("review".equalsIgnoreCase(trimmed)) {
                reviewScope = true;
            } else if ("all".equalsIgnoreCase(trimmed)) {
                allScope = true;
            } else if (trimmed.split("\\|", -1).length == 3) {
                unitKeyList.add(trimmed);
            } else {
                throw new IllegalArgumentException("deepDiveUnits元素格式错误（应为review/all或 优先级|顶层入口类|缺失根包 格式的单元key）: " + trimmed);
            }
        }
        if (reviewScope || allScope) {
            unitKeyList.addAll(chooseUnitsFromPackFile(resultDir, allScope));
        }
        List<String> distinctKeyList = new ArrayList<>(new LinkedHashSet<>(unitKeyList));
        List<String> validKeyList = chooseUnitsFromPackFile(resultDir, true);
        if (!validKeyList.isEmpty()) {
            List<String> invalidKeyList = new ArrayList<>();
            for (String key : distinctKeyList) {
                if (!validKeyList.contains(key)) {
                    invalidKeyList.add(key);
                }
            }
            if (!invalidKeyList.isEmpty()) {
                logger.warn("方法级深挖：以下显式单元key在当期分析包中不存在（可能拼错或已换期），将被跳过: {}", invalidKeyList);
            }
        }
        return distinctKeyList;
    }

    private static List<String> chooseUnitsFromPackFile(File resultDir, boolean allScope) {
        List<String> unitKeyList = new ArrayList<>();
        File packFile = new File(resultDir, CompatAnalysisPackGenerator.PACK_FILE_NAME);
        if (!packFile.isFile()) {
            logger.warn("方法级深挖：未找到分析包文件 {}", packFile.getAbsolutePath());
            return unitKeyList;
        }
        int priorityIdx = -1;
        int entryClassIdx = -1;
        int missingRootIdx = -1;
        int noiseVerdictIdx = -1;
        for (String line : JavaCG2FileUtil.readFile2List(packFile.getAbsolutePath())) {
            String[] columns = line.split(JavaCG2Constants.FLAG_TAB, -1);
            if (priorityIdx < 0) {
                List<String> headerList = Arrays.asList(columns);
                priorityIdx = headerList.indexOf("优先级");
                entryClassIdx = headerList.indexOf("顶层入口类");
                missingRootIdx = headerList.indexOf("缺失根包");
                noiseVerdictIdx = headerList.indexOf("疑似噪音类别");
                if (priorityIdx < 0 || entryClassIdx < 0 || missingRootIdx < 0) {
                    logger.error("方法级深挖：分析包文件表头缺少关键列 {}", packFile.getAbsolutePath());
                    return unitKeyList;
                }
                continue;
            }
            if (columns.length <= missingRootIdx || !columns[priorityIdx].matches("P[0-3]B?")) {
                continue;
            }
            if (!allScope) {
                String noiseVerdict = noiseVerdictIdx >= 0 && columns.length > noiseVerdictIdx ? columns[noiseVerdictIdx] : "";
                if (StringUtils.isNotBlank(noiseVerdict)) {
                    continue;
                }
            }
            unitKeyList.add(columns[priorityIdx] + "|" + columns[entryClassIdx] + "|" + columns[missingRootIdx]);
        }
        return unitKeyList;
    }

    /**
     * 读取 _jacg_used_config.md 中指定配置段“当前使用参数值”的代码块内容
     */
    public static List<String> readUsedConfigValueLines(File resultDir, String sectionKeyword) {
        File usedConfigFile = new File(resultDir, USED_CONFIG_FILE_NAME);
        if (!usedConfigFile.isFile()) {
            return null;
        }
        List<String> lines = JavaCG2FileUtil.readFile2List(usedConfigFile.getAbsolutePath(), null);
        boolean sectionFound = false;
        boolean valueFound = false;
        boolean inCode = false;
        List<String> valueLines = new ArrayList<>();
        for (String line : lines) {
            if (!sectionFound) {
                if (line.startsWith("## ") && line.contains(sectionKeyword)) {
                    sectionFound = true;
                }
                continue;
            }
            if (line.startsWith("## ")) {
                break;
            }
            if (!valueFound) {
                if (line.contains("当前使用参数值")) {
                    valueFound = true;
                }
                continue;
            }
            String trimmed = line.trim();
            if (!inCode) {
                if (trimmed.startsWith("```")) {
                    inCode = true;
                }
                continue;
            }
            if (trimmed.startsWith("```")) {
                break;
            }
            if (!trimmed.isEmpty()) {
                valueLines.add(trimmed);
            }
        }
        return sectionFound && valueFound ? valueLines : null;
    }

    public static String readProjectClassScopeExpression(File resultDir) {
        List<String> lines = readUsedConfigValueLines(resultDir, "project_class_scope.av");
        return lines == null || lines.isEmpty() ? null : StringUtils.join(lines, "\n").trim();
    }

    public static List<String> readOrganizationPackagePrefixes(File resultDir) {
        return readUsedConfigValueLines(resultDir, "organization_package_prefixes.properties");
    }

    /**
     * 从全量结果文件收集实际参与检查的 jar 路径集合
     */
    public static Set<String> collectInvolvedJarPaths(File resultDir) {
        File allFile = new File(resultDir, RunnerJarCompatibilityCheckFast.FILE_NAME_ALL);
        if (!allFile.isFile()) {
            return null;
        }
        List<String> lines = JavaCG2FileUtil.readFile2List(allFile.getAbsolutePath());
        if (lines.isEmpty()) {
            return new LinkedHashSet<>();
        }
        String[] header = lines.get(0).split(JavaCG2Constants.FLAG_TAB, -1);
        int jarColumnIndex = CompatTableUtil.findColumn(header, "引用类所在jar文件路径");
        if (jarColumnIndex < 0) {
            return null;
        }
        Set<String> jarPathSet = new LinkedHashSet<>();
        for (int i = 1; i < lines.size(); i++) {
            String[] columns = lines.get(i).split(JavaCG2Constants.FLAG_TAB, -1);
            if (columns.length > jarColumnIndex && StringUtils.isNotBlank(columns[jarColumnIndex])) {
                jarPathSet.add(columns[jarColumnIndex]);
            }
        }
        return jarPathSet;
    }
}