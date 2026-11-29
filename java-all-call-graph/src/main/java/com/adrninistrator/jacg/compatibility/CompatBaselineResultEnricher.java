package com.adrninistrator.jacg.compatibility;

import com.adrninistrator.jacg.compatibility.handler.CalleeMethodCheckHandler;
import com.adrninistrator.jacg.compatibility.handler.UsedOtherFieldCheckHandler;
import com.adrninistrator.jacg.compatibility.result.CompatTableUtil;
import com.adrninistrator.jacg.compatibility.runner.CompatAnalysisPackGenerator;
import com.adrninistrator.jacg.compatibility.runner.RunnerJarCompatibilityCheckFast;
import com.adrninistrator.jacg.dto.compatibility.FieldSignature;
import com.adrninistrator.jacg.dto.compatibility.MethodSignature;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.File;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.StandardOpenOption;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * 升级基线结果增强（2026-11-14）
 * <p>
 * 基于 {@link CompatibilityBaselineIndex}（升级前全量包索引），对兼容性检查结果做增强：
 * - 方法/字段级结果文件（b.* / c.*）附加“升级前存在性”“升级删除数”列；
 * - 生成“6.升级基线方法字段变更汇总.md”。
 * <p>
 * 数据来源严格限定为升级前/后全量发布包内的 jar，不依赖任何外部依赖声明文件。
 * 结果增强失败不影响检查主流程，由调用方决定是否捕获异常。
 *
 * @author adrninistrator
 * @since 4.1.2.2
 */
public final class CompatBaselineResultEnricher {

    private static final Logger logger = LoggerFactory.getLogger(CompatBaselineResultEnricher.class);

    /**
     * 结果文件新增列：升级前存在性
     */
    public static final String COLUMN_BASELINE_STATUS = "升级前存在性";

    /**
     * 结果文件新增列：升级删除数
     */
    public static final String COLUMN_REMOVED_IN_UPGRADE_NUM = "升级删除数";

    /**
     * 方法/字段级升级基线汇总文件
     */
    public static final String FILE_NAME_METHOD_FIELD_SUMMARY = "6.升级基线方法字段变更汇总.md";

    /**
     * 升级删除清单（去重、带旧包 jar 归属，供补 jar/升级依赖）
     */
    public static final String FILE_NAME_UPGRADE_DELETED = "8.升级删除清单.md";

    /**
     * 旧包/新包 jar 级变更清单
     */
    public static final String FILE_NAME_JAR_CHANGE = "9.升级jar变更清单.md";

    /**
     * 类级结果文件（1.*）
     */
    public static final List<String> CLASS_LEVEL_RESULT_FILE_NAMES = Collections.unmodifiableList(Arrays.asList(
            RunnerJarCompatibilityCheckFast.FILE_NAME_ALL,
            RunnerJarCompatibilityCheckFast.FILE_NAME_REVIEW,
            RunnerJarCompatibilityCheckFast.FILE_NAME_EMPTY_CHAIN));

    // 结果文件列名（按表头名称定位，避免 header 调整顺序时静默错列）
    private static final String COL_MISSING_CLASS = "被引用的类名";
    private static final String COL_CALLEE_CLASS = "被调用类名";
    private static final String COL_CALLEE_METHOD = "被调用方法";
    private static final String COL_CALLEE_RETURN_TYPE = "被调用方法返回类型";
    private static final String COL_FIELD_CLASS = "被使用字段所在类";
    private static final String COL_FIELD_NAME = "被使用字段名称";
    private static final String COL_FIELD_TYPE = "被使用字段类型";
    private static final String STATUS_UPGRADE_DELETED = "旧包有（升级删除）";
    private static final Pattern JAR_VERSION_PATTERN = Pattern.compile("^(.*?)-\\d[^/]*\\.jar$");

    /**
     * 需要附加升级基线列的方法/字段级结果文件
     */
    public static final List<String> METHOD_LEVEL_RESULT_FILE_NAMES = Collections.unmodifiableList(Arrays.asList(
            CalleeMethodCheckHandler.FILE_NAME_CLASS_NOT_FOUND_ALL,
            CalleeMethodCheckHandler.FILE_NAME_CLASS_NOT_FOUND_REVIEW,
            CalleeMethodCheckHandler.FILE_NAME_CLASS_NOT_FOUND_EMPTY_CHAIN,
            CalleeMethodCheckHandler.FILE_NAME_ALL,
            CalleeMethodCheckHandler.FILE_NAME_REVIEW,
            CalleeMethodCheckHandler.FILE_NAME_EMPTY_CHAIN,
            CalleeMethodCheckHandler.FILE_NAME_COMPILER_PRODUCT_ALL,
            CalleeMethodCheckHandler.FILE_NAME_COMPILER_PRODUCT_REVIEW,
            CalleeMethodCheckHandler.FILE_NAME_COMPILER_PRODUCT_EMPTY_CHAIN,
            UsedOtherFieldCheckHandler.FILE_NAME_CLASS_NOT_FOUND,
            UsedOtherFieldCheckHandler.FILE_NAME,
            UsedOtherFieldCheckHandler.FILE_NAME_COMPILER_PRODUCT));

    /**
     * 汇总文件只统计数据全集（_全量/_被使用字段所在类未找到），
     * 不统计 _人工复核/_链空汇总（与全集是包含关系，重复计数会误导）；
     * 不统计 b.3/c.3（编译器产物噪音，不属于真实信号）。
     */
    public static final List<String> SUMMARY_RESULT_FILE_NAMES = Collections.unmodifiableList(Arrays.asList(
            CalleeMethodCheckHandler.FILE_NAME_CLASS_NOT_FOUND_ALL,
            CalleeMethodCheckHandler.FILE_NAME_ALL,
            UsedOtherFieldCheckHandler.FILE_NAME_CLASS_NOT_FOUND,
            UsedOtherFieldCheckHandler.FILE_NAME));

    private CompatBaselineResultEnricher() {
    }

    /**
     * 给方法/字段级结果文件附加升级基线列，并生成“6.升级基线方法字段变更汇总.md”
     *
     * @param resultDir 结果目录
     * @param baseline  升级前全量包索引
     * @return 实际附加列的文件数（已包含该列的文件会跳过，保证可重复调用）
     */
    public static int enrichMethodLevelResult(File resultDir, CompatibilityBaselineIndex baseline) throws Exception {
        if (resultDir == null || baseline == null) {
            return 0;
        }
        int enrichedFileNum = 0;
        for (String fileName : METHOD_LEVEL_RESULT_FILE_NAMES) {
            File file = new File(resultDir, fileName);
            if (!file.isFile() || file.length() == 0) {
                continue;
            }
            if (enrichBaselineFile(file, baseline)) {
                enrichedFileNum++;
            }
        }
        writeMethodFieldSummary(resultDir);
        return enrichedFileNum;
    }

    /**
     * 给类级结果文件（1.*）附加升级基线列
     */
    public static int enrichClassLevelResult(File resultDir, CompatibilityBaselineIndex baseline) throws Exception {
        if (resultDir == null || baseline == null) {
            return 0;
        }
        int enrichedFileNum = 0;
        for (String fileName : CLASS_LEVEL_RESULT_FILE_NAMES) {
            File file = new File(resultDir, fileName);
            if (!file.isFile() || file.length() == 0) {
                continue;
            }
            if (enrichClassLevelFile(file, baseline)) {
                enrichedFileNum++;
            }
        }
        return enrichedFileNum;
    }

    private static boolean enrichClassLevelFile(File file, CompatibilityBaselineIndex baseline) throws Exception {
        List<String> lines = Files.readAllLines(file.toPath(), StandardCharsets.UTF_8);
        if (lines.isEmpty()) {
            return false;
        }
        String headerLine = lines.get(0);
        if (headerLine.contains(COLUMN_BASELINE_STATUS)) {
            return false;
        }
        int missingClassIndex = CompatTableUtil.findColumn(headerLine.split("\t", -1), COL_MISSING_CLASS);
        if (missingClassIndex < 0) {
            logger.warn("类级结果文件缺少列[{}]，跳过基线增强: {}", COL_MISSING_CLASS, file.getAbsolutePath());
            return false;
        }
        List<String> resultLines = new ArrayList<>(lines.size());
        resultLines.add(headerLine + "\t" + COLUMN_BASELINE_STATUS + "\t" + COLUMN_REMOVED_IN_UPGRADE_NUM);
        for (int i = 1; i < lines.size(); i++) {
            String line = lines.get(i);
            if (line.trim().isEmpty()) {
                resultLines.add(line);
                continue;
            }
            String[] columns = line.split("\t", -1);
            if (columns.length <= missingClassIndex) {
                resultLines.add(line + "\t\t");
                continue;
            }
            String missingClass = columns[missingClassIndex];
            String status;
            int removed = 0;
            if (CompatibilityClassUtil.isJdkClass(missingClass, baseline)) {
                status = "JDK 类（基线不适用）";
            } else if (baseline.containsClass(missingClass)) {
                status = STATUS_UPGRADE_DELETED;
                removed = 1;
            } else {
                status = "旧包也无（历史遗留）";
            }
            resultLines.add(line + "\t" + status + "\t" + removed);
        }
        Files.write(file.toPath(), resultLines, StandardCharsets.UTF_8);
        return true;
    }

    /**
     * 生成升级删除清单（8.升级删除清单.md）：去重 + 旧包 jar 归属 + 新包同 artifact 版本 + 建议动作
     *
     * @param resultDir 结果目录
     * @param baseline  旧包索引
     * @param newRoots  新包根目录（用于判断旧 artifact 在新包中的版本/是否存在）
     */
    public static void writeUpgradeDeletedList(File resultDir, CompatibilityBaselineIndex baseline,
                                                List<File> newRoots) throws Exception {
        if (resultDir == null || baseline == null) {
            return;
        }
        Map<String, String> newJars = new LinkedHashMap<>();
        if (newRoots != null) {
            for (File newRoot : newRoots) {
                if (newRoot != null && newRoot.exists()) {
                    newJars.putAll(collectJars(newRoot));
                }
            }
        }
        Map<String, UpgradeDeletedItem> itemMap = new LinkedHashMap<>();
        List<String> fileNames = new ArrayList<>();
        // 类级 + 方法/字段级全量文件（均已在调用前附加基线列）
        fileNames.add(RunnerJarCompatibilityCheckFast.FILE_NAME_ALL);
        fileNames.addAll(SUMMARY_RESULT_FILE_NAMES);
        for (String fileName : fileNames) {
            File file = new File(resultDir, fileName);
            if (!file.isFile() || file.length() == 0) {
                continue;
            }
            List<String> lines = Files.readAllLines(file.toPath(), StandardCharsets.UTF_8);
            if (lines.isEmpty()) {
                continue;
            }
            String[] header = lines.get(0).split("\t", -1);
            int statusIndex = CompatTableUtil.findColumn(header, COLUMN_BASELINE_STATUS);
            if (statusIndex < 0) {
                logger.warn("结果文件缺少[{}]列，跳过升级删除清单统计: {}", COLUMN_BASELINE_STATUS, file.getAbsolutePath());
                continue;
            }
            for (int i = 1; i < lines.size(); i++) {
                String[] columns = lines.get(i).split("\t", -1);
                if (columns.length <= statusIndex || !STATUS_UPGRADE_DELETED.equals(columns[statusIndex])) {
                    continue;
                }
                String type;
                String name;
                String className;
                String memberType = null;
                String source;
                if (fileName.equals(RunnerJarCompatibilityCheckFast.FILE_NAME_ALL)) {
                    int missingClassIndex = CompatTableUtil.findColumn(header, COL_MISSING_CLASS);
                    if (missingClassIndex < 0 || columns.length <= missingClassIndex) {
                        continue;
                    }
                    type = "类";
                    className = columns[missingClassIndex];
                    name = className;
                    source = "类引用";
                } else if (fileName.equals(CalleeMethodCheckHandler.FILE_NAME_CLASS_NOT_FOUND_ALL)) {
                    int classIndex = CompatTableUtil.findColumn(header, COL_CALLEE_CLASS);
                    if (classIndex < 0 || columns.length <= classIndex) {
                        continue;
                    }
                    type = "类";
                    className = columns[classIndex];
                    name = className;
                    source = "类调用";
                } else if (fileName.equals(CalleeMethodCheckHandler.FILE_NAME_ALL)) {
                    int classIndex = CompatTableUtil.findColumn(header, COL_CALLEE_CLASS);
                    int methodIndex = CompatTableUtil.findColumn(header, COL_CALLEE_METHOD);
                    if (classIndex < 0 || methodIndex < 0 || columns.length <= Math.max(classIndex, methodIndex)) {
                        continue;
                    }
                    type = "方法";
                    className = columns[classIndex];
                    // b.2 的“被调用方法”列本身为 类名:方法(参数)；兼容仅方法名的格式
                    name = columns[methodIndex].contains(":") ? columns[methodIndex] : className + ":" + columns[methodIndex];
                    source = "方法调用";
                    int methodTypeIndex = CompatTableUtil.findColumn(header, COL_CALLEE_RETURN_TYPE);
                    if (methodTypeIndex >= 0 && columns.length > methodTypeIndex) {
                        memberType = columns[methodTypeIndex];
                    }
                } else if (fileName.equals(UsedOtherFieldCheckHandler.FILE_NAME_CLASS_NOT_FOUND)) {
                    int classIndex = CompatTableUtil.findColumn(header, COL_FIELD_CLASS);
                    if (classIndex < 0 || columns.length <= classIndex) {
                        continue;
                    }
                    type = "字段所在类";
                    className = columns[classIndex];
                    name = className;
                    source = "字段所在类";
                } else if (fileName.equals(UsedOtherFieldCheckHandler.FILE_NAME)) {
                    int classIndex = CompatTableUtil.findColumn(header, COL_FIELD_CLASS);
                    int fieldIndex = CompatTableUtil.findColumn(header, COL_FIELD_NAME);
                    if (classIndex < 0 || fieldIndex < 0 || columns.length <= Math.max(classIndex, fieldIndex)) {
                        continue;
                    }
                    type = "字段";
                    className = columns[classIndex];
                    name = className + ":" + columns[fieldIndex];
                    source = "字段使用";
                    int fieldTypeIndex = CompatTableUtil.findColumn(header, COL_FIELD_TYPE);
                    if (fieldTypeIndex >= 0 && columns.length > fieldTypeIndex) {
                        memberType = columns[fieldTypeIndex];
                    }
                } else {
                    continue;
                }
                String key = type + "|" + name;
                UpgradeDeletedItem item = itemMap.get(key);
                if (item == null) {
                    item = new UpgradeDeletedItem(type, name, className, memberType, source);
                    itemMap.put(key, item);
                } else {
                    item.addSource(source);
                }
                item.count++;
            }
        }
        if (itemMap.isEmpty()) {
            return;
        }
        List<UpgradeDeletedItem> itemList = new ArrayList<>(itemMap.values());
        itemList.sort((o1, o2) -> {
            int typeCompare = o1.type.compareTo(o2.type);
            return typeCompare != 0 ? typeCompare : o1.name.compareTo(o2.name);
        });
        List<String> lines = new ArrayList<>();
        lines.add("# 升级删除清单");
        lines.add("");
        lines.add("> 仅统计旧包有、新包无的缺失类/方法/字段（去重）；旧包 jar 用于判断补回哪个 jar 或升级哪个依赖。");
        lines.add("");
        lines.add("> “来源”列区分实际使用（方法调用/字段使用/类调用）与仅类引用；“版本分支/替代实现”列仅表示同 artifact 版本变化，不等于安全：可能是删除、改名或双版本分支，需人工确认。");
        lines.add("");
        lines.add("| 类型 | 缺失类/方法/字段 | 旧包声明类 | 旧包jar | 旧包artifact | 新包同artifact | 来源 | ABI断裂 | 版本分支/替代实现 | 建议动作 | 记录数 |");
        lines.add("|---|---|---|---|---|---|---|---|---|---|---:|");
        // 声明类本身缺失时，方法/字段根因是类缺失（NoClassDefFoundError），不重复计为方法级 ABI
        Set<String> missingClassSet = new LinkedHashSet<>();
        for (UpgradeDeletedItem item : itemList) {
            if ("类".equals(item.type) || "字段所在类".equals(item.type)) {
                missingClassSet.add(item.className);
            }
        }
        for (UpgradeDeletedItem item : itemList) {
            String declaringClass = genDeclaringClass(baseline, item);
            Set<String> jarPaths = genItemJarPaths(baseline, item);
            if (jarPaths.isEmpty()) {
                jarPaths = baseline.getJarPaths(item.className);
            }
            String jarText = jarPaths.isEmpty() ? "未知" : StringUtils.join(jarPaths, "，");
            Set<String> oldArtifacts = new LinkedHashSet<>();
            for (String jarPath : jarPaths) {
                oldArtifacts.add(genArtifactKey(new File(jarPath).getName()));
            }
            List<String> newSameArtifactJars = new ArrayList<>();
            for (String newJarName : newJars.keySet()) {
                if (oldArtifacts.contains(genArtifactKey(newJarName))) {
                    newSameArtifactJars.add(newJarName);
                }
            }
            String newArtifactText = newSameArtifactJars.isEmpty() ? "无" : StringUtils.join(newSameArtifactJars, "，");
            // 同 artifact 但 jar 名/版本不同：可能是版本分支/双版本支持（如 disruptor 3/4），只提示不自动降级
            boolean versionBranchSuspected = !newSameArtifactJars.isEmpty()
                    && !newSameArtifactJars.containsAll(simpleJarNames(jarPaths));
            String versionBranchHint = versionBranchSuspected
                    ? "同 artifact 版本变化（可能是删除/改名/双版本分支，需人工确认；不能据此判为安全）" : "—";
            // ABI：方法/字段被实际调用或使用；类仅被引用不计入 ABI（可能是可选依赖/版本分支）
            boolean abiBreak = ("方法".equals(item.type) || "字段".equals(item.type))
                    && (item.sourceSet.contains("方法调用") || item.sourceSet.contains("字段使用"));
            String abiText = abiBreak
                    ? (missingClassSet.contains(declaringClass) ? "是（声明类缺失）" : "是")
                    : ("方法".equals(item.type) || "字段".equals(item.type) ? "否（仅类引用）" : "—");
            String action;
            if (jarPaths.isEmpty()) {
                action = "未知（旧包索引未记录 jar）";
            } else if (newSameArtifactJars.isEmpty()) {
                action = "补回旧 jar 或升级调用方";
            } else if (newSameArtifactJars.containsAll(simpleJarNames(jarPaths))) {
                action = "新包仍有同名 jar（类被移除）";
            } else {
                action = "同 artifact 版本变化，人工确认（删除/改名/版本分支）";
            }
            lines.add("| " + item.type + " | " + item.name + " | " + declaringClass + " | " + jarText + " | "
                    + StringUtils.join(oldArtifacts, "，") + " | " + newArtifactText + " | "
                    + StringUtils.join(item.sourceSet, "，") + " | " + abiText + " | "
                    + versionBranchHint + " | " + action + " | " + item.count + " |");
        }
        Files.write(new File(resultDir, FILE_NAME_UPGRADE_DELETED).toPath(), lines, StandardCharsets.UTF_8);
    }

    /**
     * 生成旧包/新包 jar 级变更清单（9.升级jar变更清单.md）
     *
     * @param resultDir 结果目录
     * @param oldRoot   旧包根目录/文件
     * @param newRoots  新包根目录列表
     */
    public static void writeJarChangeReport(File resultDir, File oldRoot, List<File> newRoots) throws Exception {
        if (resultDir == null || oldRoot == null || !oldRoot.exists()) {
            return;
        }
        Map<String, String> oldJars = collectJars(oldRoot);
        Map<String, String> newJars = new LinkedHashMap<>();
        if (newRoots != null) {
            for (File newRoot : newRoots) {
                if (newRoot != null && newRoot.exists()) {
                    newJars.putAll(collectJars(newRoot));
                }
            }
        }
        // 三个分区互斥：仅新增、仅消失、同 artifact 版本变化（同名未变化的不出现）
        Map<String, List<String>> oldByArtifact = groupByArtifact(oldJars.keySet());
        Map<String, List<String>> newByArtifact = groupByArtifact(newJars.keySet());
        Set<String> allArtifacts = new LinkedHashSet<>();
        allArtifacts.addAll(oldByArtifact.keySet());
        allArtifacts.addAll(newByArtifact.keySet());
        List<String> added = new ArrayList<>();
        List<String> removed = new ArrayList<>();
        List<String> versionChanges = new ArrayList<>();
        for (String artifact : allArtifacts) {
            List<String> oldNames = oldByArtifact.get(artifact);
            List<String> newNames = newByArtifact.get(artifact);
            if (oldNames == null) {
                added.addAll(newNames);
                continue;
            }
            if (newNames == null) {
                removed.addAll(oldNames);
                continue;
            }
            Set<String> oldOnly = new LinkedHashSet<>(oldNames);
            oldOnly.removeAll(newNames);
            Set<String> newOnly = new LinkedHashSet<>(newNames);
            newOnly.removeAll(oldNames);
            if (oldOnly.isEmpty() && newOnly.isEmpty()) {
                continue;
            }
            if (!oldOnly.isEmpty() && !newOnly.isEmpty()) {
                versionChanges.add(StringUtils.join(oldOnly, "，") + " → " + StringUtils.join(newOnly, "，"));
            } else if (!oldOnly.isEmpty()) {
                removed.addAll(oldOnly);
            } else {
                added.addAll(newOnly);
            }
        }
        if (added.isEmpty() && removed.isEmpty() && versionChanges.isEmpty()) {
            return;
        }
        Collections.sort(added);
        Collections.sort(removed);
        Collections.sort(versionChanges);
        List<String> lines = new ArrayList<>();
        lines.add("# 升级 jar 变更清单");
        lines.add("");
        lines.add("> 比较旧包/新包中的 jar 文件名（不含解析产物合并 jar）；版本变化按 artifact 前缀识别。");
        lines.add("> 三个分区互斥：新增/消失/版本变化不会重复计数；同名未变化的 jar 不列出。");
        if (!added.isEmpty()) {
            lines.add("");
            lines.add("## 新增 jar");
            lines.add("");
            lines.add("| jar |");
            lines.add("|---|");
            for (String jar : added) {
                lines.add("| " + jar + " |");
            }
        }
        if (!removed.isEmpty()) {
            lines.add("");
            lines.add("## 消失 jar");
            lines.add("");
            lines.add("| jar |");
            lines.add("|---|");
            for (String jar : removed) {
                lines.add("| " + jar + " |");
            }
        }
        if (!versionChanges.isEmpty()) {
            lines.add("");
            lines.add("## 版本变化");
            lines.add("");
            lines.add("| 旧包 jar | 新包 jar |");
            lines.add("|---|---|");
            for (String change : versionChanges) {
                int arrow = change.indexOf(" → ");
                lines.add("| " + change.substring(0, arrow) + " | " + change.substring(arrow + 3) + " |");
            }
        }
        Files.write(new File(resultDir, FILE_NAME_JAR_CHANGE).toPath(), lines, StandardCharsets.UTF_8);
    }

    private static Map<String, List<String>> groupByArtifact(Set<String> jarNames) {
        Map<String, List<String>> map = new LinkedHashMap<>();
        for (String jarName : jarNames) {
            map.computeIfAbsent(genArtifactKey(jarName), k -> new ArrayList<>()).add(jarName);
        }
        return map;
    }

    private static String genArtifactKey(String jarName) {
        Matcher matcher = JAR_VERSION_PATTERN.matcher(jarName);
        return matcher.matches() ? matcher.group(1) : jarName;
    }

    /**
     * 升级删除项的旧包 jar 归属：方法/字段沿旧包父类/接口查找实际声明类，避免把继承成员归到子类 jar
     */
    private static String genDeclaringClass(CompatibilityBaselineIndex baseline, UpgradeDeletedItem item) {
        if ("方法".equals(item.type) && item.memberType != null) {
            String methodWithArgs = StringUtils.substringAfter(item.name, ":");
            String declaringClass = baseline.findMethodDeclaringClass(new MethodSignature(item.className, methodWithArgs, item.memberType));
            return declaringClass == null ? item.className : declaringClass;
        }
        if ("字段".equals(item.type) && item.memberType != null) {
            String fieldName = StringUtils.substringAfter(item.name, ":");
            String declaringClass = baseline.findFieldDeclaringClass(new FieldSignature(item.className, fieldName, item.memberType));
            return declaringClass == null ? item.className : declaringClass;
        }
        return item.className;
    }

    private static Set<String> genItemJarPaths(CompatibilityBaselineIndex baseline, UpgradeDeletedItem item) {
        if ("方法".equals(item.type) && item.memberType != null) {
            String methodWithArgs = StringUtils.substringAfter(item.name, ":");
            return baseline.getMethodJarPathsInHierarchy(new MethodSignature(item.className, methodWithArgs, item.memberType));
        }
        if ("字段".equals(item.type) && item.memberType != null) {
            String fieldName = StringUtils.substringAfter(item.name, ":");
            return baseline.getFieldJarPathsInHierarchy(new FieldSignature(item.className, fieldName, item.memberType));
        }
        return baseline.getJarPaths(item.className);
    }

    private static Set<String> simpleJarNames(Set<String> jarPaths) {
        Set<String> jarNames = new LinkedHashSet<>();
        for (String jarPath : jarPaths) {
            jarNames.add(new File(jarPath).getName());
        }
        return jarNames;
    }

    private static Map<String, String> collectJars(File root) {
        Map<String, String> jarMap = new LinkedHashMap<>();
        collectJars(root, jarMap);
        return jarMap;
    }

    private static void collectJars(File file, Map<String, String> jarMap) {
        if (file == null || !file.exists()) {
            return;
        }
        if (file.isDirectory()) {
            File[] children = file.listFiles();
            if (children == null) {
                return;
            }
            for (File child : children) {
                collectJars(child, jarMap);
            }
            return;
        }
        if (file.getName().endsWith(".jar") && !file.getName().contains("javacg2_merged")) {
            jarMap.put(file.getName(), file.getAbsolutePath());
        }
    }

    /**
     * 在 0.分析总览.md 追加升级基线概况（幂等）
     */
    public static void appendBaselineOverview(File resultDir) throws Exception {
        if (resultDir == null) {
            return;
        }
        File overviewFile = new File(resultDir, CompatAnalysisPackGenerator.OVERVIEW_FILE_NAME);
        File packFile = new File(resultDir, CompatAnalysisPackGenerator.PACK_FILE_NAME);
        if (!overviewFile.isFile() || !packFile.isFile()) {
            return;
        }
        String overview = new String(Files.readAllBytes(overviewFile.toPath()), StandardCharsets.UTF_8);
        if (overview.contains("升级基线概况")) {
            return;
        }
        List<String> lines = Files.readAllLines(packFile.toPath(), StandardCharsets.UTF_8);
        if (lines.isEmpty()) {
            return;
        }
        String[] header = lines.get(0).split("\t", -1);
        int statusIndex = -1;
        for (int i = 0; i < header.length; i++) {
            if (COLUMN_BASELINE_STATUS.equals(header[i])) {
                statusIndex = i;
                break;
            }
        }
        if (statusIndex < 0) {
            logger.warn("决策单元文件缺少[{}]列，跳过基线概况: {}", COLUMN_BASELINE_STATUS, packFile.getAbsolutePath());
            return;
        }
        Map<String, Integer> statusCountMap = new LinkedHashMap<>();
        for (int i = 1; i < lines.size(); i++) {
            String[] columns = lines.get(i).split("\t", -1);
            if (columns.length <= statusIndex) {
                continue;
            }
            String status = columns[statusIndex];
            if (StringUtils.isBlank(status)) {
                continue;
            }
            statusCountMap.merge(status, 1, Integer::sum);
        }
        if (statusCountMap.isEmpty()) {
            return;
        }
        StringBuilder sb = new StringBuilder();
        sb.append("\n## 5. 升级基线概况\n\n");
        sb.append("| ").append(COLUMN_BASELINE_STATUS).append(" | 决策单元数 |\n");
        sb.append("|---|---:|\n");
        for (Map.Entry<String, Integer> entry : statusCountMap.entrySet()) {
            sb.append("| ").append(entry.getKey()).append(" | ").append(entry.getValue()).append(" |\n");
        }
        Files.write(overviewFile.toPath(), sb.toString().getBytes(StandardCharsets.UTF_8), StandardOpenOption.APPEND);
    }


    private static class UpgradeDeletedItem {
        private final String type;
        private final String name;
        private final String className;
        // 方法返回类型 / 字段类型，用于沿父类/接口查找实际声明类
        private final String memberType;
        // 来源：方法调用/字段使用/类调用/类引用
        private final Set<String> sourceSet = new LinkedHashSet<>();
        private int count;

        private UpgradeDeletedItem(String type, String name, String className, String memberType, String source) {
            this.type = type;
            this.name = name;
            this.className = className;
            this.memberType = memberType;
            addSource(source);
        }

        private void addSource(String source) {
            if (source != null) {
                sourceSet.add(source);
            }
        }
    }

    /**
     * 给单个结果文件附加升级基线列；已包含该列时直接跳过
     */
    private static boolean enrichBaselineFile(File file, CompatibilityBaselineIndex baseline) throws Exception {
        List<String> lines = Files.readAllLines(file.toPath(), StandardCharsets.UTF_8);
        if (lines.isEmpty()) {
            return false;
        }
        // 幂等：同一结果目录重复调用时不重复追加列
        if (lines.get(0).contains(COLUMN_BASELINE_STATUS)) {
            logger.info("结果文件已包含升级基线列，跳过: {}", file.getAbsolutePath());
            return false;
        }
        String fileName = file.getName();
        boolean methodLevel = fileName.startsWith("b.");
        boolean classOnlyFile = fileName.startsWith("b.1") || fileName.startsWith("c.1");
        String[] header = lines.get(0).split("\t", -1);
        int classIndex = CompatTableUtil.findColumn(header, methodLevel ? COL_CALLEE_CLASS : COL_FIELD_CLASS);
        int memberIndex = CompatTableUtil.findColumn(header, methodLevel ? COL_CALLEE_METHOD : COL_FIELD_NAME);
        int typeIndex = CompatTableUtil.findColumn(header, methodLevel ? COL_CALLEE_RETURN_TYPE : COL_FIELD_TYPE);
        if (classIndex < 0 || (!classOnlyFile && (memberIndex < 0 || typeIndex < 0))) {
            logger.warn("结果文件缺少基线增强所需列，跳过: {}", file.getAbsolutePath());
            return false;
        }
        int maxIndex = classOnlyFile ? classIndex : Math.max(classIndex, Math.max(memberIndex, typeIndex));
        List<String> resultLines = new ArrayList<>(lines.size());
        resultLines.add(lines.get(0) + "\t" + COLUMN_BASELINE_STATUS + "\t" + COLUMN_REMOVED_IN_UPGRADE_NUM);
        for (int i = 1; i < lines.size(); i++) {
            String line = lines.get(i);
            if (line.trim().isEmpty()) {
                resultLines.add(line);
                continue;
            }
            String[] columns = line.split("\t", -1);
            String status;
            int removed = 0;
            try {
                if (columns.length <= maxIndex) {
                    resultLines.add(line + "\t\t");
                    continue;
                }
                if (methodLevel) {
                    String calleeClass = columns[classIndex];
                    if (CompatibilityClassUtil.isJdkClass(calleeClass, baseline)) {
                        // JDK 类由目标环境库判定，旧发布包不包含，不能据此判为历史遗留
                        status = "JDK 类（基线不适用）";
                    } else if (classOnlyFile) {
                        boolean exists = baseline.containsClass(calleeClass);
                        status = exists ? "旧包有（升级删除）" : "旧包也无（历史遗留）";
                        removed = exists ? 1 : 0;
                    } else {
                        String calleeFull = columns[memberIndex];
                        String returnType = columns[typeIndex];
                        String methodWithArgs = calleeFull.substring(calleeFull.lastIndexOf(':') + 1);
                        String methodName = methodWithArgs.contains("(")
                                ? methodWithArgs.substring(0, methodWithArgs.indexOf('(')) : methodWithArgs;
                        if (!baseline.containsClass(calleeClass)) {
                            status = "旧包也无（历史遗留）";
                        } else if (baseline.containsMethodInHierarchy(new MethodSignature(calleeClass, methodWithArgs, returnType))) {
                            status = "旧包有（升级删除）";
                            removed = 1;
                        } else if (baseline.containsMethodNameInHierarchy(calleeClass, methodName)) {
                            status = "旧包有同名方法但签名不同";
                            removed = 1;
                        } else {
                            status = "旧包有该类但无此方法（可能为新增）";
                        }
                    }
                } else {
                    String fieldClass = columns[classIndex];
                    if (CompatibilityClassUtil.isJdkClass(fieldClass, baseline)) {
                        // JDK 类由目标环境库判定，旧发布包不包含，不能据此判为历史遗留
                        status = "JDK 类（基线不适用）";
                    } else if (classOnlyFile) {
                        boolean exists = baseline.containsClass(fieldClass);
                        status = exists ? "旧包有（升级删除）" : "旧包也无（历史遗留）";
                        removed = exists ? 1 : 0;
                    } else {
                        String fieldName = columns[memberIndex];
                        String fieldType = columns[typeIndex];
                        if (!baseline.containsClass(fieldClass)) {
                            status = "旧包也无（历史遗留）";
                        } else if (baseline.containsFieldInHierarchy(new FieldSignature(fieldClass, fieldName, fieldType))) {
                            status = "旧包有（升级删除）";
                            removed = 1;
                        } else if (baseline.containsFieldNameInHierarchy(fieldClass, fieldName)) {
                            status = "旧包有同名字段但类型不同";
                            removed = 1;
                        } else {
                            status = "旧包有该类但无此字段（可能为新增）";
                        }
                    }
                }
            } catch (Exception e) {
                status = "基线比对失败";
            }
            resultLines.add(line + "\t" + status + "\t" + removed);
        }
        Files.write(file.toPath(), resultLines, StandardCharsets.UTF_8);
        return true;
    }

    /**
     * 生成方法/字段级升级基线汇总（6.升级基线方法字段变更汇总.md）
     */
    public static void writeMethodFieldSummary(File resultDir) throws Exception {
        if (resultDir == null) {
            return;
        }
        Map<String, Map<String, Integer>> summaryMap = new LinkedHashMap<>();
        for (String fileName : SUMMARY_RESULT_FILE_NAMES) {
            File file = new File(resultDir, fileName);
            if (!file.isFile() || file.length() == 0) {
                continue;
            }
            List<String> lines = Files.readAllLines(file.toPath(), StandardCharsets.UTF_8);
            if (lines.size() <= 1) {
                continue;
            }
            Map<String, Integer> statusMap = new LinkedHashMap<>();
            for (int i = 1; i < lines.size(); i++) {
                String[] columns = lines.get(i).split("\t", -1);
                if (columns.length < 2) {
                    continue;
                }
                String status = columns[columns.length - 2];
                if (StringUtils.isBlank(status)) {
                    continue;
                }
                statusMap.merge(status, 1, Integer::sum);
            }
            if (!statusMap.isEmpty()) {
                summaryMap.put(fileName, statusMap);
            }
        }
        if (summaryMap.isEmpty()) {
            return;
        }
        List<String> summaryLines = new ArrayList<>();
        summaryLines.add("# 升级基线方法/字段变更汇总");
        summaryLines.add("");
        summaryLines.add("> 由兼容性检查自动生成；只统计全量结果文件（不统计 _人工复核/_链空汇总 子集，避免重复计数），"
                + "不统计 b.3/c.3 编译器产物噪音。");
        summaryLines.add("");
        summaryLines.add("| 结果文件 | " + COLUMN_BASELINE_STATUS + " | 条数 |");
        summaryLines.add("|---|---|---:|");
        for (Map.Entry<String, Map<String, Integer>> entry : summaryMap.entrySet()) {
            for (Map.Entry<String, Integer> statusEntry : entry.getValue().entrySet()) {
                summaryLines.add("| " + entry.getKey() + " | " + statusEntry.getKey() + " | " + statusEntry.getValue() + " |");
            }
        }
        File summaryFile = new File(resultDir, FILE_NAME_METHOD_FIELD_SUMMARY);
        Files.write(summaryFile.toPath(), summaryLines, StandardCharsets.UTF_8);
        logger.info("升级基线方法/字段汇总生成完毕: {}", summaryFile.getAbsolutePath());
    }
}