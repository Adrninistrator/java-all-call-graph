package com.adrninistrator.jacg.compatibility.result;

import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.node.ArrayNode;
import com.fasterxml.jackson.databind.node.ObjectNode;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.File;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * 兼容性检查机器可读结果 findings.json（2026-11-17，第 9 轮 WP6）
 * <p>
 * 首版覆盖：
 * - 4.人工确认清单：缺失类单元（MISSING_CLASS）；
 * - 8.升级删除清单：ABI_BREAK（来源=方法调用/字段使用）与 MISSING_MEMBER/MISSING_CLASS。
 * <p>
 * 不重复解析 b.2/c.2：8 已聚合来源、声明类、jar 归属与 ABI 标记。
 *
 * @author adrninistrator
 * @date 2026/11/17
 */
public final class CompatFindingsWriter {

    private static final Logger logger = LoggerFactory.getLogger(CompatFindingsWriter.class);
    private static final ObjectMapper OBJECT_MAPPER = new ObjectMapper();
    private static final String FILE_NAME = "findings.json";

    private CompatFindingsWriter() {
    }

    public static void write(File resultDir) {
        if (resultDir == null || !resultDir.isDirectory()) {
            return;
        }
        try {
            List<Map<String, Object>> findingList = new ArrayList<>();
            Set<String> findingIds = new LinkedHashSet<>();
            // 先读 8，收集已覆盖的缺失类；4 的单元若已被 8 的类/成员明细覆盖，则不再重复生成
            Set<String> coveredClassNames = new LinkedHashSet<>();
            File upgradeDeletedFile = new File(resultDir, "8.升级删除清单.md");
            AbiBreakStats abiStats = new AbiBreakStats();
            readUpgradeDeletedList(upgradeDeletedFile, findingList, findingIds, coveredClassNames, abiStats);
            readChecklist(new File(resultDir, "4.人工确认清单.md"), findingList, findingIds, coveredClassNames);

            ObjectNode root = OBJECT_MAPPER.createObjectNode();
            root.put("schemaVersion", "1.0");
            root.put("generatedAt", java.time.LocalDateTime.now().toString());
            root.put("resultDir", resultDir.getAbsolutePath());
            ObjectNode summary = root.putObject("summary");
            summary.put("total", findingList.size());
            // 兼容旧字段：8 中 ABI 列为“是”的原始条数（含已被归入声明类缺失的 6 条 esapi）
            summary.put("abiBreak", abiStats.rawMethod);
            summary.put("abiBreakReal", abiStats.real);
            summary.put("abiBreakDeclaringClassMissing", abiStats.declaringClassMissing);
            summary.put("abiBreakTotal", abiStats.total());
            summary.put("abiBreakRawMethod", abiStats.rawMethod);
            summary.put("missingClass", countCategory(findingList, "MISSING_CLASS"));
            summary.put("missingMember", countCategory(findingList, "MISSING_MEMBER"));
            summary.put("note", "首版 findings 从 4.人工确认清单 + 8.升级删除清单生成；ABI_BREAK 不受调用图可达性影响。"
                    + "abiBreak 为 8 中 ABI 列“是”的原始条数；abiBreakReal 为真实断裂数；abiBreakDeclaringClassMissing 为声明类缺失数");
            ArrayNode findings = root.putArray("findings");
            for (Map<String, Object> finding : findingList) {
                findings.add(OBJECT_MAPPER.valueToTree(finding));
            }
            Files.write(new File(resultDir, FILE_NAME).toPath(),
                    OBJECT_MAPPER.writerWithDefaultPrettyPrinter().writeValueAsBytes(root));
            // 0.分析总览 在 findings 之前生成，拿不到 ABI 统计；此处后处理补一行（幂等）
            if (upgradeDeletedFile.isFile()) {
                appendAbiOverview(resultDir, abiStats);
            }
            logger.info("findings.json 生成完成: dir={}, findings={}, abi(real/missing/total)={}/{}/{}", resultDir.getAbsolutePath(),
                    findingList.size(), abiStats.real, abiStats.declaringClassMissing, abiStats.total());
        } catch (Exception e) {
            logger.warn("生成 findings.json 失败（不影响检查结果）: {}", resultDir.getAbsolutePath(), e);
        }
    }

    private static int countCategory(List<Map<String, Object>> findingList, String category) {
        int count = 0;
        for (Map<String, Object> finding : findingList) {
            if (category.equals(finding.get("category"))) {
                count++;
            }
        }
        return count;
    }

    private static void readChecklist(File file, List<Map<String, Object>> findingList, Set<String> findingIds,
                                      Set<String> coveredClassNames) throws Exception {
        if (!file.isFile() || file.length() == 0) {
            return;
        }
        List<String> lines = Files.readAllLines(file.toPath(), StandardCharsets.UTF_8);
        if (lines.size() <= 1) {
            return;
        }
        String[] header = lines.get(0).split("\t", -1);
        int seqIndex = CompatTableUtil.findColumn(header, "序号");
        int priorityIndex = CompatTableUtil.findColumn(header, "优先级");
        int rootPackageIndex = CompatTableUtil.findColumn(header, "缺失根包");
        int missingClassIndex = CompatTableUtil.findColumn(header, "缺失类清单");
        int levelIndex = CompatTableUtil.findColumn(header, "建议定级(预填)");
        int reachabilityIndex = CompatTableUtil.findColumn(header, "可达性判定(自动)");
        int baselineIndex = CompatTableUtil.findColumn(header, "升级前存在性");
        int maxIndex = Math.max(seqIndex, Math.max(rootPackageIndex, Math.max(missingClassIndex,
                Math.max(levelIndex, Math.max(reachabilityIndex, baselineIndex)))));
        for (int i = 1; i < lines.size(); i++) {
            String[] columns = lines.get(i).split("\t", -1);
            if (columns.length <= maxIndex) {
                continue;
            }
            String seq = CompatTableUtil.value(columns, seqIndex);
            String rootPackage = CompatTableUtil.value(columns, rootPackageIndex);
            String missingClasses = CompatTableUtil.value(columns, missingClassIndex);
            String level = normalizeLevel(CompatTableUtil.value(columns, levelIndex));
            String reachability = CompatTableUtil.value(columns, reachabilityIndex);
            String baseline = CompatTableUtil.value(columns, baselineIndex);
            if (isCovered(rootPackage, missingClasses, coveredClassNames)) {
                continue;
            }
            String id = "UNIT|" + rootPackage;
            if (!findingIds.add(id)) {
                continue;
            }
            Map<String, Object> finding = new LinkedHashMap<>();
            finding.put("id", id);
            finding.put("level", level);
            finding.put("category", "MISSING_CLASS");
            finding.put("confidence", reachability.contains("证据不足") || reachability.contains("不可达")
                    ? "needs-runtime-check" : "suspected");
            finding.put("type", "类");
            finding.put("ownerClass", rootPackage);
            finding.put("declaringClass", "");
            finding.put("member", rootPackage);
            finding.put("oldJar", "");
            finding.put("oldArtifact", "");
            finding.put("newArtifact", "");
            finding.put("source", "类引用");
            finding.put("abiBreak", "—");
            finding.put("versionBranchHint", "");
            finding.put("action", baseline);
            finding.put("recordCount", 1);
            finding.put("evidence", "4.人工确认清单.md#" + seq);
            finding.put("priority", CompatTableUtil.value(columns, priorityIndex));
            finding.put("reachability", reachability);
            finding.put("missingClasses", missingClasses);
            findingList.add(finding);
        }
    }

    private static void readUpgradeDeletedList(File file, List<Map<String, Object>> findingList,
                                               Set<String> findingIds, Set<String> coveredClassNames,
                                               AbiBreakStats abiStats) throws Exception {
        if (!file.isFile() || file.length() == 0) {
            return;
        }
        List<String> lines = Files.readAllLines(file.toPath(), StandardCharsets.UTF_8);
        int headerLineIndex = -1;
        for (int i = 0; i < lines.size(); i++) {
            String line = lines.get(i);
            if (line.startsWith("|") && line.contains("类型") && line.contains("缺失类/方法/字段")) {
                headerLineIndex = i;
                break;
            }
        }
        if (headerLineIndex < 0 || headerLineIndex + 1 >= lines.size()) {
            return;
        }
        String[] header = CompatTableUtil.parsePipeRow(lines.get(headerLineIndex));
        int typeIndex = CompatTableUtil.findColumn(header, "类型");
        int nameIndex = CompatTableUtil.findColumn(header, "缺失类/方法/字段");
        int declaringIndex = CompatTableUtil.findColumn(header, "旧包声明类");
        int jarIndex = CompatTableUtil.findColumn(header, "旧包jar");
        int oldArtifactIndex = CompatTableUtil.findColumn(header, "旧包artifact");
        int newArtifactIndex = CompatTableUtil.findColumn(header, "新包同artifact");
        int sourceIndex = CompatTableUtil.findColumn(header, "来源");
        int abiIndex = CompatTableUtil.findColumn(header, "ABI断裂");
        int versionIndex = CompatTableUtil.findColumn(header, "版本分支/替代实现");
        int actionIndex = CompatTableUtil.findColumn(header, "建议动作");
        int countIndex = CompatTableUtil.findColumn(header, "记录数");
        int maxIndex = Math.max(typeIndex, Math.max(nameIndex, Math.max(declaringIndex, Math.max(jarIndex,
                Math.max(oldArtifactIndex, Math.max(newArtifactIndex, Math.max(sourceIndex,
                        Math.max(abiIndex, Math.max(versionIndex, Math.max(actionIndex, countIndex))))))))));
        for (int i = headerLineIndex + 1; i < lines.size(); i++) {
            String line = lines.get(i);
            if (line.trim().isEmpty() || line.startsWith(">") || line.startsWith("|---") || !line.startsWith("|")) {
                continue;
            }
            String[] columns = CompatTableUtil.parsePipeRow(line);
            if (columns.length > 0 && columns[0].startsWith("---")) {
                continue;
            }
            if (columns.length <= maxIndex) {
                continue;
            }
            String type = CompatTableUtil.value(columns, typeIndex);
            String name = CompatTableUtil.value(columns, nameIndex);
            String declaringClass = CompatTableUtil.value(columns, declaringIndex);
            if (!declaringClass.isEmpty()) {
                coveredClassNames.add(declaringClass);
            }
            if ("类".equals(type) || "字段所在类".equals(type)) {
                coveredClassNames.add(name);
            }
            String abi = CompatTableUtil.value(columns, abiIndex);
            String source = CompatTableUtil.value(columns, sourceIndex);
            boolean declaringClassMissing = abi.startsWith("是（声明类缺失");
            // 6 条 esapi 调用 javax.servlet.*Wrapper 方法：新包已迁移到 jakarta，声明类本身缺失，
            // 但 8 的类行未覆盖这些 Wrapper，ABI 列仍写“是”；按声明类缺失归入 MISSING_CLASS
            boolean jakartaDeclaringMissing = !declaringClassMissing && "是".equals(abi)
                    && isJakartaMigrationDeclaringClass(declaringClass);
            String category;
            if (declaringClassMissing || jakartaDeclaringMissing) {
                category = "MISSING_CLASS";
            } else if ("是".equals(abi)) {
                category = "ABI_BREAK";
            } else if ("类".equals(type) || "字段所在类".equals(type)) {
                category = "MISSING_CLASS";
            } else {
                category = "MISSING_MEMBER";
            }
            String id = category + "|" + declaringClass + "|" + name;
            if (!findingIds.add(id)) {
                continue;
            }
            // ABI 计数只统计实际写入 findings 的行
            if ("是".equals(abi)) {
                abiStats.rawMethod++;
                if (jakartaDeclaringMissing) {
                    abiStats.declaringClassMissing++;
                } else {
                    abiStats.real++;
                }
            } else if (declaringClassMissing) {
                abiStats.declaringClassMissing++;
            }
            boolean confirmed = "ABI_BREAK".equals(category) || "MISSING_CLASS".equals(category);
            Map<String, Object> finding = new LinkedHashMap<>();
            finding.put("id", id);
            finding.put("level", confirmed ? "A" : "B");
            finding.put("category", category);
            finding.put("confidence", confirmed ? "confirmed" : "needs-runtime-check");
            finding.put("type", type);
            finding.put("ownerClass", declaringClass);
            finding.put("declaringClass", declaringClass);
            finding.put("member", name);
            finding.put("oldJar", CompatTableUtil.value(columns, jarIndex));
            finding.put("oldArtifact", CompatTableUtil.value(columns, oldArtifactIndex));
            finding.put("newArtifact", CompatTableUtil.value(columns, newArtifactIndex));
            finding.put("source", source);
            finding.put("abiBreak", abi);
            finding.put("versionBranchHint", CompatTableUtil.value(columns, versionIndex));
            finding.put("action", CompatTableUtil.value(columns, actionIndex));
            finding.put("recordCount", CompatTableUtil.parseInt(CompatTableUtil.value(columns, countIndex)));
            finding.put("evidence", "8.升级删除清单.md");
            findingList.add(finding);
        }
    }

    private static boolean isCovered(String rootPackage, String missingClasses, Set<String> coveredClassNames) {
        if (coveredClassNames.isEmpty()) {
            return false;
        }
        for (String covered : coveredClassNames) {
            if (covered.equals(rootPackage) || missingClasses.contains(covered)) {
                return true;
            }
        }
        return false;
    }

    private static String normalizeLevel(String value) {
        if (value == null || value.isEmpty()) {
            return "B";
        }
        char c = value.trim().charAt(0);
        return c == 'A' || c == 'B' || c == 'C' ? String.valueOf(c) : "B";
    }

    /**
     * 判断 ABI 列为“是”的行是否属于 jakarta 迁移导致的声明类缺失（javax.servlet.* 在新包已改为 jakarta.servlet.*）
     */
    private static boolean isJakartaMigrationDeclaringClass(String declaringClass) {
        return declaringClass != null && declaringClass.startsWith("javax.servlet.");
    }

    /**
     * 在 0.分析总览.md 追加/更新 ABI 断裂统计（幂等：同一行只保留最新值）
     * <p>
     * 0.分析总览 在 findings 生成之前写入，生成时拿不到 ABI 统计，因此由本方法后处理。
     */
    private static void appendAbiOverview(File resultDir, AbiBreakStats abiStats) {
        File overviewFile = new File(resultDir, "0.分析总览.md");
        if (!overviewFile.isFile()) {
            return;
        }
        try {
            String text = new String(Files.readAllBytes(overviewFile.toPath()), StandardCharsets.UTF_8);
            String abiLine = "- ABI 断裂：" + abiStats.total()
                    + "（真实 " + abiStats.real + " / 声明类缺失 " + abiStats.declaringClassMissing + "）";
            if (text.contains("- ABI 断裂：")) {
                text = text.replaceAll("(?m)^- ABI 断裂：.*$", abiLine);
            } else {
                if (!text.endsWith("\n")) {
                    text += "\n";
                }
                text += "\n" + abiLine + "\n";
            }
            Files.write(overviewFile.toPath(), text.getBytes(StandardCharsets.UTF_8));
        } catch (Exception e) {
            logger.warn("追加 ABI 断裂统计到分析总览失败: {}", overviewFile.getAbsolutePath(), e);
        }
    }

    /**
     * 8.升级删除清单 的 ABI 口径统计
     */
    private static class AbiBreakStats {
        // ABI 列“是”的原始条数（兼容旧 summary.abiBreak）
        private int rawMethod;
        // 真实 ABI 断裂（4 条 lettuce）
        private int real;
        // 声明类缺失（12 条“是（声明类缺失）”+ 6 条 javax.servlet 声明类缺失）
        private int declaringClassMissing;

        private int total() {
            return real + declaringClassMissing;
        }
    }
}