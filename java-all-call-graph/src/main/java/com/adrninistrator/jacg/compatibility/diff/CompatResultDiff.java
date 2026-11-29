package com.adrninistrator.jacg.compatibility.diff;

import com.adrninistrator.jacg.compatibility.handler.CalleeMethodCheckHandler;
import com.adrninistrator.jacg.compatibility.handler.UsedOtherFieldCheckHandler;
import com.adrninistrator.jacg.compatibility.runner.RunnerJarCompatibilityCheckFast;
import com.adrninistrator.javacg2.util.JavaCG2FileUtil;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.File;
import java.nio.file.Files;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.function.Predicate;

/**
 * 兼容性检查两期结果对比（2026-10-18）
 * <p>
 * 对比同一项目两期兼容性检查结果的差异，只报新增（新有旧无——回归风险需排查）与消失（旧有新无——已修复或已忽略）。
 * 三个维度：
 * <ul>
 *   <li>类级：1.被引用的不存在的类信息_全量，记录键=引用类|缺失类</li>
 *   <li>方法级：b.2问题记录+b.3编译器产物噪音记录合并，记录键=调用方法|被调用方法（调用边身份）</li>
 *   <li>字段级：c.2问题记录+c.3编译期常量噪音记录合并，记录键=使用字段的方法|字段所在类|字段名</li>
 * </ul>
 * <p>
 * 键设计不含记录类型列——噪音降级（b.2移至b.3 / c.2移至c.3）会改写类型文本（桥接签名差异含同类同名方法明细），
 * 以边/字段为身份保证跨版本对比时降级转移不产生差异（实测守恒：project-a 502=502、14=14，0新增0消失）。
 * <p>
 * 结果文件名与列布局直接引用结果写入方的常量/布局（写入方演进时本类同仓同步修改，避免跨仓耦合静默漂移）。
 *
 * @author adrninistrator
 * @since 4.1.2.3
 */
public class CompatResultDiff {

    private static final Logger logger = LoggerFactory.getLogger(CompatResultDiff.class);

    private static final int DIFF_SAMPLE_MAX_NUM = 20;

    /*
        对比用的记录键
        类级：引用类（第1列）| 被引用的缺失类（第6列）—— 与 RunnerJarCompatibilityCheckFast 文件头一致
        方法级：调用方法（第2列）| 被调用方法（第9列）—— 与 CalleeMethodCheckHandler 文件头一致
        字段级：使用字段的方法（第2列）| 字段所在类（第10列）| 字段名（第9列）—— 与 UsedOtherFieldCheckHandler 文件头一致
     */
    private static final int CLASS_COLUMN_ER = 0;
    private static final int CLASS_COLUMN_EE = 5;
    private static final int METHOD_COLUMN_CALLER = 1;
    private static final int METHOD_COLUMN_CALLEE = 8;
    private static final int FIELD_COLUMN_USE_METHOD = 1;
    private static final int FIELD_COLUMN_FIELD_NAME = 8;
    private static final int FIELD_COLUMN_FIELD_CLASS = 9;

    /**
     * 对比两期结果目录（目录类型自动识别，两期类型须一致）
     * <p>
     * 两期均为类级分析包目录（含1.被引用的不存在的类信息_全量）：执行类级对比，方法级/字段级不对比；
     * 两期均为方法级结果目录（含b.2）：执行方法级与字段级对比，类级不对比；
     * 两期类型不一致或均不含结果文件：抛出 IllegalArgumentException。
     *
     * @param oldResultDir 旧期结果目录路径
     * @param newResultDir 新期结果目录路径
     * @return 对比结果
     */
    public static CompatDiffResult diff(String oldResultDir, String newResultDir) {
        checkDir(oldResultDir);
        checkDir(newResultDir);
        boolean oldIsClassDir = isClassLevelResultDir(oldResultDir);
        boolean newIsClassDir = isClassLevelResultDir(newResultDir);
        if (oldIsClassDir != newIsClassDir) {
            throw new IllegalArgumentException("两期结果目录类型不一致（一期为类级结果目录，一期为方法级结果目录），无法对比: "
                    + oldResultDir + " / " + newResultDir);
        }
        if (oldIsClassDir) {
            return diff(oldResultDir, newResultDir, null, null);
        }
        // 方法级目录入参：类级不对比
        if (!isMethodLevelResultDir(oldResultDir) || !isMethodLevelResultDir(newResultDir)) {
            throw new IllegalArgumentException("兼容性检查结果目录不含类级或方法级结果文件: " + oldResultDir);
        }
        return diff(null, null, oldResultDir, newResultDir);
    }

    /**
     * 对比两期结果（各维度目录显式指定，方法级目录可为null）
     * <p>
     * 类级目录非null时对比类级记录（需两期目录均含类级全量结果文件）；
     * 方法级目录非null时对比方法级与字段级记录（字段级结果文件与方法级位于同一目录）；
     * 某维度目录为null时该维度不对比（结果中对应section为null）。
     *
     * @param oldClassDir  旧期类级分析包目录路径（可为null——仅对比方法级时）
     * @param newClassDir  新期类级分析包目录路径（可为null）
     * @param oldMethodDir 旧期方法级结果目录路径（可为null——该期未执行方法级检查）
     * @param newMethodDir 新期方法级结果目录路径（可为null）
     * @return 对比结果
     */
    public static CompatDiffResult diff(String oldClassDir, String newClassDir, String oldMethodDir, String newMethodDir) {
        CompatDiffSection classSection = null;
        if (oldClassDir != null && newClassDir != null) {
            checkDir(oldClassDir);
            checkDir(newClassDir);
            Set<String> oldRecords = readClassRecords(oldClassDir);
            Set<String> newRecords = readClassRecords(newClassDir);
            classSection = genSection(oldRecords, newRecords,
                    key -> StringUtils.substringBefore(key, "|") + " -> " + StringUtils.substringAfter(key, "|"),
                    key -> genMissingRootPackage(StringUtils.substringAfter(key, "|")));
        }

        CompatDiffSection methodSection = null;
        CompatDiffSection fieldSection = null;
        String methodLevelNote = null;
        String fieldLevelNote = null;
        if (oldMethodDir != null && newMethodDir != null) {
            checkDir(oldMethodDir);
            checkDir(newMethodDir);
            Set<String> oldMethodRecords = readMethodLevelRecords(oldMethodDir);
            Set<String> newMethodRecords = readMethodLevelRecords(newMethodDir);
            if (oldMethodRecords != null && newMethodRecords != null) {
                methodSection = genSection(oldMethodRecords, newMethodRecords,
                        key -> StringUtils.substringBefore(key, "|") + " -> " + StringUtils.substringAfter(key, "|"),
                        key -> {
                            String calleeMethod = StringUtils.substringAfter(key, "|");
                            String calleeClassName = StringUtils.substringBeforeLast(calleeMethod, ":");
                            return StringUtils.isBlank(calleeClassName) ? "未知" : genMissingRootPackage(calleeClassName);
                        });

                Set<String> oldFieldRecords = readFieldLevelRecords(oldMethodDir);
                Set<String> newFieldRecords = readFieldLevelRecords(newMethodDir);
                if (oldFieldRecords != null && newFieldRecords != null) {
                    fieldSection = genSection(oldFieldRecords, newFieldRecords,
                            key -> {
                                String[] parts = key.split("\\|", -1);
                                String useMethod = parts.length >= 1 ? parts[0] : "";
                                String fieldClass = parts.length >= 2 ? parts[1] : "";
                                String fieldName = parts.length >= 3 ? parts[2] : "";
                                return useMethod + " -> " + fieldClass + "." + fieldName;
                            },
                            key -> {
                                String[] parts = key.split("\\|", -1);
                                String fieldClassName = parts.length >= 2 ? parts[1] : "";
                                return StringUtils.isBlank(fieldClassName) ? "未知" : genMissingRootPackage(fieldClassName);
                            });
                } else {
                    fieldLevelNote = "某期无字段级结果文件，未对比字段级记录";
                }
            } else {
                methodLevelNote = "某期无方法级结果文件，未对比方法级与字段级记录";
            }
        } else {
            methodLevelNote = "某期无方法级结果目录，未对比方法级与字段级记录";
        }

        logger.info("兼容性检查两期结果对比完成: oldClass={}, newClass={}, oldMethod={}, newMethod={}, methodCompared={}, fieldCompared={}",
                oldClassDir, newClassDir, oldMethodDir, newMethodDir, methodSection != null, fieldSection != null);
        return new CompatDiffResult(classSection, methodSection, fieldSection, methodLevelNote, fieldLevelNote);
    }

    /**
     * 严格文件对比：逐文件字节级比较两期结果目录（2026-11-04）
     *
     * <p>与 {@link #diff(String, String)} 的“缺失记录集合”口径互补，可发现：
     * 文件存在性差异（如 a.* 是否产出）、文本后缀差异（如 catch 守卫标注）、行顺序差异、表头/列变化。
     *
     * <p>参与对比的文件：目录下直接包含的 .md/.tsv 结果文件；
     * 排除 0.分析总览.md（含输出目录路径）、_jacg_*（配置副本）、_compat_*、xlsx、log。
     *
     * @param oldResultDir 旧期结果目录
     * @param newResultDir 新期结果目录
     * @return 严格对比结果
     */
    public static CompatStrictDiffResult strictFileDiff(String oldResultDir, String newResultDir) {
        return strictFileDiff(oldResultDir, newResultDir, null);
    }

    /**
     * 严格文件对比（可指定文件名过滤，用于类级/方法级文件分组对比）
     *
     * @param oldResultDir   旧期结果目录
     * @param newResultDir   新期结果目录
     * @param fileNameFilter 文件名过滤（null=对比全部可比文件）；返回 true 才参与对比
     * @return 严格对比结果
     */
    public static CompatStrictDiffResult strictFileDiff(String oldResultDir, String newResultDir,
                                                        Predicate<String> fileNameFilter) {
        checkDir(oldResultDir);
        checkDir(newResultDir);
        Map<String, File> oldFiles = listComparableResultFiles(oldResultDir, fileNameFilter);
        Map<String, File> newFiles = listComparableResultFiles(newResultDir, fileNameFilter);
        List<String> missingFiles = new ArrayList<>();
        List<String> extraFiles = new ArrayList<>();
        List<String> differentFiles = new ArrayList<>();
        int comparedFiles = 0;
        int identicalFiles = 0;
        for (Map.Entry<String, File> entry : oldFiles.entrySet()) {
            String fileName = entry.getKey();
            File newFile = newFiles.get(fileName);
            if (newFile == null) {
                missingFiles.add(fileName);
                continue;
            }
            comparedFiles++;
            if (isSameContent(entry.getValue(), newFile)) {
                identicalFiles++;
            } else {
                differentFiles.add(fileName);
            }
        }
        for (String fileName : newFiles.keySet()) {
            if (!oldFiles.containsKey(fileName)) {
                extraFiles.add(fileName);
            }
        }
        logger.info("兼容性检查严格文件对比完成: old={}, new={}, compared={}, identical={}, missing={}, extra={}, different={}",
                oldResultDir, newResultDir, comparedFiles, identicalFiles, missingFiles.size(),
                extraFiles.size(), differentFiles.size());
        return new CompatStrictDiffResult(comparedFiles, identicalFiles, missingFiles, extraFiles, differentFiles);
    }

    /*
        以下为内部读取与聚合逻辑
     */

    // 列出参与严格对比的结果文件（按文件名排序）
    private static Map<String, File> listComparableResultFiles(String resultDir, Predicate<String> fileNameFilter) {
        Map<String, File> fileMap = new TreeMap<>();
        File[] files = new File(resultDir).listFiles(File::isFile);
        if (files == null) {
            return fileMap;
        }
        for (File file : files) {
            String fileName = file.getName();
            if (isComparableResultFile(fileName) && (fileNameFilter == null || fileNameFilter.test(fileName))) {
                fileMap.put(fileName, file);
            }
        }
        return fileMap;
    }

    /*
        是否参与严格对比：.md/.tsv 结果文件；
        排除 0.分析总览（含输出目录路径）、_jacg_*（配置副本）、_compat_*（临时文件）
     */
    private static boolean isComparableResultFile(String fileName) {
        if (!fileName.endsWith(".md") && !fileName.endsWith(".tsv")) {
            return false;
        }
        return !fileName.startsWith("0.") && !fileName.startsWith("_jacg_") && !fileName.startsWith("_compat_");
    }

    // 字节级比较两个文件内容
    private static boolean isSameContent(File oldFile, File newFile) {
        try {
            if (oldFile.length() != newFile.length()) {
                return false;
            }
            return Arrays.equals(Files.readAllBytes(oldFile.toPath()), Files.readAllBytes(newFile.toPath()));
        } catch (Exception e) {
            logger.warn("读取结果文件失败，按内容不同处理: {} / {}", oldFile.getAbsolutePath(), newFile.getAbsolutePath(), e);
            return false;
        }
    }

    // 判断目录是否类级分析包结果目录（含类级全量结果文件）
    private static boolean isClassLevelResultDir(String resultDir) {
        return new File(resultDir, RunnerJarCompatibilityCheckFast.FILE_NAME_ALL).isFile();
    }

    // 判断目录是否方法级结果目录（含b.2全量结果文件）
    private static boolean isMethodLevelResultDir(String resultDir) {
        return new File(resultDir, CalleeMethodCheckHandler.FILE_NAME_ALL).isFile();
    }

    private static void checkDir(String dir) {
        if (StringUtils.isBlank(dir) || !new File(dir).isDirectory()) {
            throw new IllegalArgumentException("兼容性检查结果目录不存在: " + dir);
        }
    }

    /*
        读取类级记录（key: 引用类|缺失类），文件不存在返回null
        读取 RunnerJarCompatibilityCheckFast.FILE_NAME_ALL（1.被引用的不存在的类信息_全量）
     */
    private static Set<String> readClassRecords(String resultDir) {
        File resultFile = new File(resultDir, RunnerJarCompatibilityCheckFast.FILE_NAME_ALL);
        if (!resultFile.isFile()) {
            return null;
        }
        Set<String> records = new LinkedHashSet<>();
        readRecordFile(resultFile, columns -> columns.length < 6 ? null
                : columns[CLASS_COLUMN_ER] + "|" + columns[CLASS_COLUMN_EE], records);
        return records;
    }

    /*
        读取方法级记录（b.2问题 + b.3编译器产物噪音合并，key: 调用方法|被调用方法），b.2不存在返回null
        b.3不存在时忽略（兼容未启用噪音规则的旧版本结果）
     */
    private static Set<String> readMethodLevelRecords(String resultDir) {
        File problemFile = new File(resultDir, CalleeMethodCheckHandler.FILE_NAME_ALL);
        if (!problemFile.isFile()) {
            return null;
        }
        Set<String> records = new LinkedHashSet<>();
        readRecordFile(problemFile, columns -> columns.length < 9 ? null
                : columns[METHOD_COLUMN_CALLER] + "|" + columns[METHOD_COLUMN_CALLEE], records);
        File noiseFile = new File(resultDir, CalleeMethodCheckHandler.FILE_NAME_COMPILER_PRODUCT_ALL);
        if (noiseFile.isFile()) {
            readRecordFile(noiseFile, columns -> columns.length < 9 ? null
                    : columns[METHOD_COLUMN_CALLER] + "|" + columns[METHOD_COLUMN_CALLEE], records);
        }
        return records;
    }

    /*
        读取字段级记录（c.2问题 + c.3编译期常量噪音合并，key: 使用字段的方法|字段所在类|字段名），c.2不存在返回null
        c.3不存在时忽略（兼容未启用噪音规则的旧版本结果）
     */
    private static Set<String> readFieldLevelRecords(String resultDir) {
        File problemFile = new File(resultDir, UsedOtherFieldCheckHandler.FILE_NAME);
        if (!problemFile.isFile()) {
            return null;
        }
        Set<String> records = new LinkedHashSet<>();
        readRecordFile(problemFile, columns -> columns.length < 10 ? null
                : columns[FIELD_COLUMN_USE_METHOD] + "|" + columns[FIELD_COLUMN_FIELD_CLASS] + "|" + columns[FIELD_COLUMN_FIELD_NAME], records);
        File noiseFile = new File(resultDir, UsedOtherFieldCheckHandler.FILE_NAME_COMPILER_PRODUCT);
        if (noiseFile.isFile()) {
            readRecordFile(noiseFile, columns -> columns.length < 10 ? null
                    : columns[FIELD_COLUMN_USE_METHOD] + "|" + columns[FIELD_COLUMN_FIELD_CLASS] + "|" + columns[FIELD_COLUMN_FIELD_NAME], records);
        }
        return records;
    }

    // 逐行读取结果文件并按keyGen生成记录键（null跳过该行）
    private interface RecordKeyGenerator {
        String gen(String[] columns);
    }

    private static void readRecordFile(File recordFile, RecordKeyGenerator keyGen, Set<String> records) {
        try {
            List<String> lines = JavaCG2FileUtil.readFile2List(recordFile.getAbsolutePath(), "_never_match_prefix_");
            for (int i = 1; i < lines.size(); i++) {
                String line = lines.get(i);
                if (StringUtils.isBlank(line)) {
                    continue;
                }
                String[] columns = line.split("\t", -1);
                String key = keyGen.gen(columns);
                if (key != null) {
                    records.add(key);
                }
            }
        } catch (Exception e) {
            throw new IllegalArgumentException("读取兼容性检查结果文件失败: " + recordFile.getAbsolutePath() + ", " + e.getMessage());
        }
    }

    // 生成单个维度的差异结果
    private interface SampleGenerator {
        String gen(String key);
    }

    private interface RootGenerator {
        String gen(String key);
    }

    private static CompatDiffSection genSection(Set<String> oldRecords, Set<String> newRecords,
                                                SampleGenerator sampleGen, RootGenerator rootGen) {
        Set<String> added = new LinkedHashSet<>(newRecords);
        added.removeAll(oldRecords);
        Set<String> removed = new LinkedHashSet<>(oldRecords);
        removed.removeAll(newRecords);

        Map<String, Integer> addedByRoot = aggregateByRoot(added, rootGen);
        Map<String, Integer> removedByRoot = aggregateByRoot(removed, rootGen);
        List<String> addedSamples = genSamples(added, sampleGen);
        List<String> removedSamples = genSamples(removed, sampleGen);

        return new CompatDiffSection(oldRecords.size(), newRecords.size(), added.size(), removed.size(),
                addedByRoot, removedByRoot, addedSamples, removedSamples, added, removed);
    }

    private static Map<String, Integer> aggregateByRoot(Set<String> records, RootGenerator rootGen) {
        Map<String, Integer> resultMap = new LinkedHashMap<>();
        for (String record : records) {
            resultMap.merge(rootGen.gen(record), 1, Integer::sum);
        }
        return resultMap;
    }

    private static List<String> genSamples(Set<String> records, SampleGenerator sampleGen) {
        List<String> sampleList = new ArrayList<>();
        for (String record : records) {
            if (sampleList.size() >= DIFF_SAMPLE_MAX_NUM) {
                break;
            }
            sampleList.add(sampleGen.gen(record));
        }
        return sampleList;
    }

    // 生成缺失类/字段所在类根包（包名前3段，不足3段时用完整类名）
    private static String genMissingRootPackage(String className) {
        String[] segments = StringUtils.split(className, '.');
        if (segments == null || segments.length < 3) {
            return className;
        }
        return segments[0] + "." + segments[1] + "." + segments[2];
    }
}
