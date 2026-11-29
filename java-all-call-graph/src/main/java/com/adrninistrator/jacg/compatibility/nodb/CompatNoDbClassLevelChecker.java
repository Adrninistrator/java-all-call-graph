package com.adrninistrator.jacg.compatibility.nodb;

import com.adrninistrator.jacg.common.DC;
import com.adrninistrator.jacg.common.JACGConstants;
import com.adrninistrator.jacg.common.enums.DbTableInfoEnum;
import com.adrninistrator.jacg.compatibility.CompatibilityRecordClassifier;
import com.adrninistrator.jacg.compatibility.handler.DupClassCheckHandler;
import com.adrninistrator.jacg.compatibility.runner.RunnerJarCompatibilityCheckFast;
import com.adrninistrator.jacg.util.JACGClassMethodUtil;
import com.adrninistrator.javacg2.common.JavaCG2Constants;
import com.adrninistrator.javacg2.dto.accessflag.JavaCG2AccessFlags;
import com.adrninistrator.javacg2.util.JavaCG2ByteCodeUtil;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.conf.enums.ConfigCompatKeyEnum;
import com.adrninistrator.jacg.conf.enums.OtherConfigFileUseListEnum;
import com.adrninistrator.jacg.el.enums.ElConfigEnum;
import com.adrninistrator.jacg.el.manager.ElManager;
import com.adrninistrator.jacg.writer.WriterSupportHeader;
import org.apache.commons.io.IOUtils;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.BufferedReader;
import java.io.File;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;

/**
 * 类级兼容性检查（无主库内存版，2026-11-07）
 * <p>
 * 不写 class-only H2，直接用方法级解析产物生成与 RunnerJarCompatibilityCheckFast 相同的类级结果：
 * 1.* 全量/人工复核/链空汇总、a.1/a.2 重复同名类信息（a.3 默认空文件）。
 * <p>
 * 已验证（runlocal）：
 * - 1.* 三类文件在默认配置、真实包前缀 + focus/ignore EL 下逐行一致（含引用位置列）；
 * - a.1/a.2 逐行一致。
 * 限制：多环境库目前使用第一个环境库；a.3 非空场景未实现（默认 class-only 模式下通常为空）。
 *
 * @author adrninistrator
 * @date 2026/11/7
 */
public class CompatNoDbClassLevelChecker {
    private static final Logger logger = LoggerFactory.getLogger(CompatNoDbClassLevelChecker.class);

    private static final String FLAG_TAB = "\t";

    // 环境库类名集合缓存：key=环境库文件规范路径，文件大小/修改时间变化时失效
    private static final Map<String, CachedEnvClassNames> ENV_CLASS_NAME_CACHE = new ConcurrentHashMap<>();
    // 环境库缓存最大数量，避免长期运行加载过多环境库
    private static final int ENV_CLASS_NAME_CACHE_MAX_SIZE = 8;

    private final ConfigureWrapper configureWrapper;
    private final File parserOutputDir;
    private final String resultDirPath;

    // a.3 所需：方法/字段信息（原始类 + 重复同名类，按 jarNum 区分）
    private final Map<String, List<MethodEntry>> methodInfoMap = new HashMap<>();
    private final Map<String, List<MethodEntry>> dupMethodInfoMap = new HashMap<>();
    private final Map<String, List<FieldEntry>> fieldInfoMap = new HashMap<>();
    private final Map<String, List<FieldEntry>> dupFieldInfoMap = new HashMap<>();
    // 跳过项目编译类表达式结果缓存：类名 -> 是否跳过
    private final Map<String, Boolean> skipCompiledProjectClassCache = new HashMap<>();

    public CompatNoDbClassLevelChecker(ConfigureWrapper configureWrapper, File parserOutputDir, String resultDirPath) {
        this.configureWrapper = configureWrapper;
        this.parserOutputDir = parserOutputDir;
        this.resultDirPath = resultDirPath;
    }

    public boolean check() {
        long startTime = System.currentTimeMillis();
        try {
            // ① 类存在性 + 向上追溯（环境库取第一个；多环境后续扩展）
            List<String> envDbPathList = configureWrapper.getOtherConfigList(OtherConfigFileUseListEnum.OCFULE_COMPATIBILITY_OTHER_H2_DB_PATH);
            int maxTraceDepth = configureWrapper.getMainConfig(ConfigCompatKeyEnum.CKE_COMPAT_TRACE_DEPTH_LIMIT);

            ElManager elManager = new ElManager(configureWrapper, ElConfigEnum.values(), resultDirPath);
            CompatibilityRecordClassifier classifier = new CompatibilityRecordClassifier(elManager);
            // 本次会重新编译的项目类：命中时跳过其作为引用发起方的记录
            com.adrninistrator.jacg.compatibility.SkipCompiledProjectExpression skipCompiledProjectExpression =
                    com.adrninistrator.jacg.compatibility.SkipCompiledProjectExpression.from(configureWrapper, resultDirPath);
            // 存在性使用“被解析类 + 全部环境库”的完整类名集合（与 DB 路径逐库查询语义一致，支持多环境库）
            Set<String> allClassNameSet = loadAllClassNameSet(envDbPathList);
            // 追溯使用第一个环境库参与类名映射（保持与原 DB 路径一致的 BFS tie-break）；存在性以上面的完整集合为准
            File traceEnvDbFile = envDbPathList == null || envDbPathList.isEmpty() ? null : new File(envDbPathList.get(0));
            CompatNoDbIndex index = new CompatNoDbIndex(parserOutputDir, traceEnvDbFile,
                    maxTraceDepth, elManager, false, true, true);
            index.setProjectClassExpression(new com.adrninistrator.jacg.compatibility.ProjectClassExpression(elManager));
            index.load();

            // ② 类基础信息
            Map<Integer, String> jarFullPathMap = loadJarFullPathMap();
            Map<String, String[]> classInfoMap = loadClassInfoMap();
            Map<String, List<String>> conditionalMap = loadConditionalOnClass();
            loadMethodAndFieldInfo();

            // ③ 1.* 结果文件
            String fullPath = new File(resultDirPath, RunnerJarCompatibilityCheckFast.FILE_NAME_ALL).getAbsolutePath();
            String reviewPath = new File(resultDirPath, RunnerJarCompatibilityCheckFast.FILE_NAME_REVIEW).getAbsolutePath();
            String emptyPath = new File(resultDirPath, RunnerJarCompatibilityCheckFast.FILE_NAME_EMPTY_CHAIN).getAbsolutePath();
            WriterSupportHeader fullWriter = new WriterSupportHeader(fullPath, RunnerJarCompatibilityCheckFast.FILE_HEADER);
            WriterSupportHeader reviewWriter = new WriterSupportHeader(reviewPath, RunnerJarCompatibilityCheckFast.FILE_HEADER);
            WriterSupportHeader emptyWriter = new WriterSupportHeader(emptyPath, RunnerJarCompatibilityCheckFast.FILE_HEADER);
            int fullNum = 0;
            int reviewNum = 0;
            int emptyNum = 0;
            int skippedCompiledProjectNum = 0;
            try {
                for (String fileName : new String[]{"class_reference.txt", "dup_class_reference.txt"}) {
                    File file = new File(parserOutputDir, fileName);
                    if (!file.isFile()) {
                        continue;
                    }
                    int[] counts = writeClassReferenceRows(file, allClassNameSet, index, elManager, classifier, jarFullPathMap,
                            classInfoMap, conditionalMap, skipCompiledProjectExpression, fullWriter, reviewWriter, emptyWriter);
                    fullNum += counts[0];
                    reviewNum += counts[1];
                    emptyNum += counts[2];
                    skippedCompiledProjectNum += counts[3];
                }
            } finally {
                IOUtils.closeQuietly(fullWriter);
                IOUtils.closeQuietly(reviewWriter);
                IOUtils.closeQuietly(emptyWriter);
            }

            // ④ a.1/a.2/a.3
            int[] dupCounts = writeDupClassReports(jarFullPathMap, classInfoMap);

            logger.info("无主库类级检查完成：全量 {}，人工复核 {}，链空 {}，跳过项目编译类 {}；a.1 {}，a.2 {}，a.3 {}；耗时 {}ms",
                    fullNum, reviewNum, emptyNum, skippedCompiledProjectNum, dupCounts[0], dupCounts[1], dupCounts[2],
                    System.currentTimeMillis() - startTime);
            writeSkipCompiledProjectStat(skippedCompiledProjectNum);
            return true;
        } catch (Throwable e) {
            logger.error("无主库类级检查失败", e);
            return false;
        }
    }

    // ---------------- 1.* 生成 ----------------

    private int[] writeClassReferenceRows(File file, Set<String> allClassNameSet, CompatNoDbIndex index,
                                          ElManager elManager, CompatibilityRecordClassifier classifier,
                                          Map<Integer, String> jarFullPathMap, Map<String, String[]> classInfoMap,
                                          Map<String, List<String>> conditionalMap,
                                          com.adrninistrator.jacg.compatibility.SkipCompiledProjectExpression skipCompiledProjectExpression,
                                          WriterSupportHeader fullWriter, WriterSupportHeader reviewWriter,
                                          WriterSupportHeader emptyWriter) throws Exception {
        int fullNum = 0;
        int reviewNum = 0;
        int emptyNum = 0;
        int skippedNum = 0;
        try (BufferedReader reader = Files.newBufferedReader(file.toPath(), StandardCharsets.UTF_8)) {
            String line;
            while ((line = reader.readLine()) != null) {
                String[] columns = line.split(FLAG_TAB, -1);
                if (columns.length < 4) {
                    continue;
                }
                String erClass = columns[0];
                String eeClass = columns[1];
                if (elManager.checkIgnoreJCCClassReference(erClass, eeClass)) {
                    continue;
                }
                String[] info = classInfoMap.get(erClass);
                if (info == null) {
                    continue;
                }
                // 本次会重新编译的项目类：跳过其作为引用发起方的记录（在目标存在性判断前）
                if (skipCompiledProjectExpression != null && skipCompiledProjectExpression.isConfigured()) {
                    Boolean skip = skipCompiledProjectClassCache.get(erClass);
                    if (skip == null) {
                        int jarNum = parseInt(info[0]);
                        skip = skipCompiledProjectExpression.isSkipClass(index.getJarType(jarNum), index.getJarPath(jarNum),
                                index.getInnerJarPath(jarNum), info[1], erClass);
                        skipCompiledProjectClassCache.put(erClass, skip);
                    }
                    if (skip) {
                        skippedNum++;
                        continue;
                    }
                }
                if (CompatNoDbIndex.isPrimitiveOrArray(eeClass) || allClassNameSet.contains(eeClass)) {
                    continue;
                }
                List<String> chain = index.trace(erClass);
                String chainText = chain.isEmpty() ? "" : String.join(">", chain) + ">" + eeClass;
                String priority = classifier.classify(erClass, eeClass, !chain.isEmpty()).getCode();
                String conditional = genConditionalOnClassValue(conditionalMap, erClass);
                String jarPath = jarFullPathMap.getOrDefault(parseInt(info[0]), "");
                String[] row = new String[]{
                        erClass,
                        conditional,
                        info[1],
                        jarPath,
                        "",
                        eeClass,
                        chainText,
                        priority,
                        columns[3]
                };
                fullWriter.writeDataInLine(row);
                fullNum++;
                if ("P0".equals(priority) || "P1".equals(priority) || "P2".equals(priority) || "P2B".equals(priority)) {
                    if (chainText.isEmpty()) {
                        emptyWriter.writeDataInLine(row);
                        emptyNum++;
                    } else {
                        reviewWriter.writeDataInLine(row);
                        reviewNum++;
                    }
                }
            }
        }
        return new int[]{fullNum, reviewNum, emptyNum, skippedNum};
    }

    // ---------------- a.1/a.2/a.3 ----------------

    private int[] writeDupClassReports(Map<Integer, String> jarFullPathMap, Map<String, String[]> classInfoMap) throws Exception {
        File dupFile = new File(parserOutputDir, "dup_class_info.txt");
        String a1Path = new File(resultDirPath, DupClassCheckHandler.FILE_NAME_DUP_CLASS_INFO).getAbsolutePath();
        String a2Path = new File(resultDirPath, DupClassCheckHandler.FILE_NAME_JAR_CONTAINS_DUP_CLASS).getAbsolutePath();
        String a3Path = new File(resultDirPath, DupClassCheckHandler.FILE_NAME_CONFLICT_PUBLIC_METHOD_FIELD).getAbsolutePath();

        int a1Num = 0;
        int a2Num = 0;
        // a.3 生成条件与 DB 路径一致：存在重复同名类时自动补写
        if (!dupFile.isFile()) {
            // 无重复类时仍生成空文件（与 DB 路径文件契约一致）
            new WriterSupportHeader(a1Path, DupClassCheckHandler.FILE_HEADER_DUP_CLASS_INFO).close();
            new WriterSupportHeader(a2Path, DupClassCheckHandler.FILE_HEADER_JAR_CONTAINS_DUP_CLASS).close();
            Files.write(new File(a3Path).toPath(), new byte[0]);
            return new int[]{0, 0, 0};
        }

        Map<String, List<String[]>> dupMap = new HashMap<>();
        forEachLine(dupFile, line -> {
            String[] columns = line.split(FLAG_TAB, -1);
            if (columns.length >= 5) {
                dupMap.computeIfAbsent(columns[0], k -> new ArrayList<>())
                        .add(new String[]{columns[3], columns[4], columns[2]});
            }
        });
        List<String> classNameList = new ArrayList<>(dupMap.keySet());
        Collections.sort(classNameList);

        WriterSupportHeader a1Writer = new WriterSupportHeader(a1Path, DupClassCheckHandler.FILE_HEADER_DUP_CLASS_INFO);
        WriterSupportHeader a2Writer = new WriterSupportHeader(a2Path, DupClassCheckHandler.FILE_HEADER_JAR_CONTAINS_DUP_CLASS);
        WriterSupportHeader a3Writer = new WriterSupportHeader(a3Path, DupClassCheckHandler.FILE_HEADER_CONFLICT_PUBLIC_METHOD_FIELD);
        Map<String, Integer> pairSeqMap = new LinkedHashMap<>();
        int classSeq = 0;
        int a3Seq = 0;
        try {
            for (String className : classNameList) {
                String[] original = classInfoMap.get(className);
                if (original == null) {
                    continue;
                }
                List<String[]> occurrenceList = new ArrayList<>();
                occurrenceList.add(new String[]{original[0], original[1], original[2]});
                occurrenceList.addAll(dupMap.get(className));

                Set<String> hashSet = new LinkedHashSet<>();
                for (String[] occurrence : occurrenceList) {
                    hashSet.add(occurrence[2]);
                }
                String multiHash = hashSet.size() > 1 ? "是" : "否";
                classSeq++;
                Set<String> jarPathSet = new LinkedHashSet<>();
                for (String[] occurrence : occurrenceList) {
                    String jarPath = jarFullPathMap.getOrDefault(parseInt(occurrence[0]), "");
                    jarPathSet.add(jarPath);
                    a1Writer.writeDataInLine(String.valueOf(classSeq), className, occurrence[1], occurrence[2],
                            multiHash, jarPath, "");
                    a1Num++;
                }
                // a.3：同一重复类组内，原始类与每个不同 HASH 的重复类比较 public 方法/字段
                for (int i = 1; i < occurrenceList.size(); i++) {
                    String[] dup = occurrenceList.get(i);
                    if (dup[2].equals(original[2])) {
                        continue;
                    }
                    a3Seq = writeConflictMethods(original, dup, className, jarFullPathMap, a3Writer, a3Seq);
                    a3Seq = writeConflictFields(original, dup, className, jarFullPathMap, a3Writer, a3Seq);
                }
                List<String> jarPathList = new ArrayList<>(jarPathSet);
                Collections.sort(jarPathList);
                for (int i = 0; i < jarPathList.size(); i++) {
                    for (int j = i + 1; j < jarPathList.size(); j++) {
                        String pairKey = jarPathList.get(i) + FLAG_TAB + jarPathList.get(j);
                        if (!pairSeqMap.containsKey(pairKey)) {
                            int pairSeq = pairSeqMap.size() + 1;
                            pairSeqMap.put(pairKey, pairSeq);
                            a2Writer.writeDataInLine(String.valueOf(pairSeq), jarPathList.get(i), "");
                            a2Writer.writeDataInLine(String.valueOf(pairSeq), jarPathList.get(j), "");
                            a2Num += 2;
                        }
                    }
                }
            }
        } finally {
            IOUtils.closeQuietly(a1Writer);
            IOUtils.closeQuietly(a2Writer);
            IOUtils.closeQuietly(a3Writer);
        }
        return new int[]{a1Num, a2Num, a3Seq};
    }

    // 比较 public 方法，写入仅在部分重复同名类存在的方法
    private int writeConflictMethods(String[] original, String[] dup, String className,
                                     Map<Integer, String> jarFullPathMap, WriterSupportHeader a3Writer, int seq) throws Exception {
        List<MethodEntry> originalMethodList = methodInfoMap.getOrDefault(className, Collections.emptyList());
        List<MethodEntry> dupMethodList = dupMethodInfoMap.getOrDefault(className + "|" + parseInt(dup[0]),
                Collections.emptyList());
        Set<String> originalCompatSet = new LinkedHashSet<>();
        Set<String> dupCompatSet = new LinkedHashSet<>();
        for (MethodEntry methodEntry : originalMethodList) {
            if (JavaCG2ByteCodeUtil.isPublicFlag(methodEntry.accessFlags)) {
                originalCompatSet.add(methodEntry.compatStr);
            }
        }
        for (MethodEntry methodEntry : dupMethodList) {
            if (JavaCG2ByteCodeUtil.isPublicFlag(methodEntry.accessFlags)) {
                dupCompatSet.add(methodEntry.compatStr);
            }
        }
        // 原始类有、重复类没有
        for (MethodEntry methodEntry : originalMethodList) {
            if (!JavaCG2ByteCodeUtil.isPublicFlag(methodEntry.accessFlags) || dupCompatSet.contains(methodEntry.compatStr)) {
                continue;
            }
            writeConflictRow(a3Writer, ++seq, JACGConstants.DESC_METHOD, className, original, dup, jarFullPathMap,
                    JACGClassMethodUtil.getMethodNameWithArgsFromFull(methodEntry.fullMethod), methodEntry.returnType);
        }
        // 重复类有、原始类没有
        for (MethodEntry methodEntry : dupMethodList) {
            if (!JavaCG2ByteCodeUtil.isPublicFlag(methodEntry.accessFlags) || originalCompatSet.contains(methodEntry.compatStr)) {
                continue;
            }
            writeConflictRow(a3Writer, ++seq, JACGConstants.DESC_METHOD, className, dup, original, jarFullPathMap,
                    JACGClassMethodUtil.getMethodNameWithArgsFromFull(methodEntry.fullMethod), methodEntry.returnType);
        }
        return seq;
    }

    // 比较 public 字段，写入仅在部分重复同名类存在的字段
    private int writeConflictFields(String[] original, String[] dup, String className,
                                    Map<Integer, String> jarFullPathMap, WriterSupportHeader a3Writer, int seq) throws Exception {
        List<FieldEntry> originalFieldList = fieldInfoMap.getOrDefault(className, Collections.emptyList());
        List<FieldEntry> dupFieldList = dupFieldInfoMap.getOrDefault(className + "|" + parseInt(dup[0]),
                Collections.emptyList());
        Set<String> originalCompatSet = new LinkedHashSet<>();
        Set<String> dupCompatSet = new LinkedHashSet<>();
        for (FieldEntry fieldEntry : originalFieldList) {
            if (JavaCG2ByteCodeUtil.isPublic(fieldEntry.modifiers)) {
                originalCompatSet.add(fieldEntry.compatStr);
            }
        }
        for (FieldEntry fieldEntry : dupFieldList) {
            if (JavaCG2ByteCodeUtil.isPublic(fieldEntry.modifiers)) {
                dupCompatSet.add(fieldEntry.compatStr);
            }
        }
        for (FieldEntry fieldEntry : originalFieldList) {
            if (!JavaCG2ByteCodeUtil.isPublic(fieldEntry.modifiers) || dupCompatSet.contains(fieldEntry.compatStr)) {
                continue;
            }
            writeConflictRow(a3Writer, ++seq, JACGConstants.DESC_FIELD, className, original, dup, jarFullPathMap,
                    fieldEntry.fieldName, fieldEntry.fieldType);
        }
        for (FieldEntry fieldEntry : dupFieldList) {
            if (!JavaCG2ByteCodeUtil.isPublic(fieldEntry.modifiers) || originalCompatSet.contains(fieldEntry.compatStr)) {
                continue;
            }
            writeConflictRow(a3Writer, ++seq, JACGConstants.DESC_FIELD, className, dup, original, jarFullPathMap,
                    fieldEntry.fieldName, fieldEntry.fieldType);
        }
        return seq;
    }

    // 写 a.3 一行：exists=存在该成员的类；notExists=不存在该成员的类
    private void writeConflictRow(WriterSupportHeader a3Writer, int seq, String type, String className,
                                  String[] exists, String[] notExists, Map<Integer, String> jarFullPathMap,
                                  String memberName, String memberType) throws Exception {
        int existsJarNum = parseInt(exists[0]);
        int notExistsJarNum = parseInt(notExists[0]);
        a3Writer.writeDataInLine(String.valueOf(seq),
                type,
                className,
                exists[1],
                jarFullPathMap.getOrDefault(existsJarNum, ""),
                "",
                memberName,
                memberType,
                notExists[1],
                jarFullPathMap.getOrDefault(notExistsJarNum, ""),
                "");
    }

    // ---------------- 加载辅助 ----------------

    // 加载方法/字段信息（a.3 使用；dup_* 按 jarNum 区分）
    private void loadMethodAndFieldInfo() throws Exception {
        File methodInfoFile = new File(parserOutputDir, "method_info.txt");
        if (methodInfoFile.isFile()) {
            forEachLine(methodInfoFile, line -> {
                String[] columns = line.split(FLAG_TAB, -1);
                if (columns.length < 8) {
                    return;
                }
                String fullMethod = columns[0];
                int accessFlags = parseInt(columns[1]);
                String returnType = withArrayDimensions(columns[2], columns[3]);
                MethodEntry methodEntry = new MethodEntry(fullMethod, accessFlags, returnType, parseInt(columns[7]));
                methodInfoMap.computeIfAbsent(StringUtils.substringBefore(fullMethod, ":"),
                        k -> new ArrayList<>()).add(methodEntry);
            });
        }
        File dupMethodInfoFile = new File(parserOutputDir, "dup_method_info.txt");
        if (dupMethodInfoFile.isFile()) {
            forEachLine(dupMethodInfoFile, line -> {
                String[] columns = line.split(FLAG_TAB, -1);
                if (columns.length < 8) {
                    return;
                }
                String fullMethod = columns[0];
                int accessFlags = parseInt(columns[1]);
                String returnType = withArrayDimensions(columns[2], columns[3]);
                int jarNum = parseInt(columns[7]);
                MethodEntry methodEntry = new MethodEntry(fullMethod, accessFlags, returnType, jarNum);
                dupMethodInfoMap.computeIfAbsent(StringUtils.substringBefore(fullMethod, ":") + "|" + jarNum,
                        k -> new ArrayList<>()).add(methodEntry);
            });
        }
        File fieldInfoFile = new File(parserOutputDir, "field_info.txt");
        if (fieldInfoFile.isFile()) {
            forEachLine(fieldInfoFile, line -> {
                FieldEntry fieldEntry = parseFieldEntry(line);
                if (fieldEntry != null) {
                    fieldInfoMap.computeIfAbsent(fieldEntry.className, k -> new ArrayList<>()).add(fieldEntry);
                }
            });
        }
        File dupFieldInfoFile = new File(parserOutputDir, "dup_field_info.txt");
        if (dupFieldInfoFile.isFile()) {
            forEachLine(dupFieldInfoFile, line -> {
                FieldEntry fieldEntry = parseFieldEntry(line);
                if (fieldEntry != null) {
                    dupFieldInfoMap.computeIfAbsent(fieldEntry.className + "|" + fieldEntry.jarNum,
                            k -> new ArrayList<>()).add(fieldEntry);
                }
            });
        }
    }

    private FieldEntry parseFieldEntry(String line) {
        String[] columns = line.split(FLAG_TAB, -1);
        if (columns.length < 13) {
            return null;
        }
        String className = columns[0];
        String fieldName = columns[1];
        String fieldType = withArrayDimensions(columns[2], columns[3]);
        String modifiers = columns[5];
        int staticFlag = parseInt(columns[7]);
        int jarNum = parseInt(columns[12]);
        return new FieldEntry(className, fieldName, fieldType, modifiers, staticFlag, jarNum);
    }

    private String withArrayDimensions(String type, String dimensions) {
        int dim = parseInt(dimensions);
        if (dim <= 0) {
            return type;
        }
        StringBuilder sb = new StringBuilder(type);
        for (int i = 0; i < dim; i++) {
            sb.append("[]");
        }
        return sb.toString();
    }

    private static class MethodEntry {
        private final String fullMethod;
        private final int accessFlags;
        private final String returnType;
        private final int jarNum;
        private final String compatStr;

        private MethodEntry(String fullMethod, int accessFlags, String returnType, int jarNum) {
            this.fullMethod = fullMethod;
            this.accessFlags = accessFlags;
            this.returnType = returnType;
            this.jarNum = jarNum;
            this.compatStr = JavaCG2ByteCodeUtil.getModifiersString(accessFlags) + JavaCG2Constants.FLAG_COLON
                    + new JavaCG2AccessFlags(accessFlags).isStatic() + JavaCG2Constants.FLAG_COLON
                    + returnType + JavaCG2Constants.FLAG_COLON + fullMethod;
        }
    }

    private static class FieldEntry {
        private final String className;
        private final String fieldName;
        private final String fieldType;
        private final String modifiers;
        private final int staticFlag;
        private final int jarNum;
        private final String compatStr;

        private FieldEntry(String className, String fieldName, String fieldType, String modifiers,
                           int staticFlag, int jarNum) {
            this.className = className;
            this.fieldName = fieldName;
            this.fieldType = fieldType;
            this.modifiers = modifiers;
            this.staticFlag = staticFlag;
            this.jarNum = jarNum;
            this.compatStr = modifiers + JavaCG2Constants.FLAG_COLON + staticFlag + JavaCG2Constants.FLAG_COLON
                    + className + JavaCG2Constants.FLAG_COLON + fieldType + JavaCG2Constants.FLAG_COLON + fieldName;
        }
    }

    // 类存在性集合：被解析类 + 全部环境库（完整类名）
    private Set<String> loadAllClassNameSet(List<String> envDbPathList) throws Exception {
        Set<String> resultSet = new LinkedHashSet<>(1 << 18);
        for (String fileName : new String[]{"class_info.txt", "dup_class_info.txt"}) {
            File file = new File(parserOutputDir, fileName);
            if (!file.isFile()) {
                continue;
            }
            forEachLine(file, line -> {
                String[] columns = line.split(FLAG_TAB, -1);
                if (!columns[0].isEmpty()) {
                    resultSet.add(columns[0]);
                }
            });
        }
        if (envDbPathList != null) {
            Class.forName("org.h2.Driver");
            for (String envDbPath : envDbPathList) {
                Set<String> envClassNameSet = loadEnvClassNameSet(envDbPath);
                if (envClassNameSet != null) {
                    resultSet.addAll(envClassNameSet);
                }
            }
        }
        return resultSet;
    }

    /**
     * 加载环境库全部类名（按环境库文件大小/修改时间缓存，重复检查时无需重新查询 H2）
     *
     * @return null: 环境库文件不存在
     */
    private Set<String> loadEnvClassNameSet(String envDbPath) throws Exception {
        String fileName = envDbPath.endsWith(JACGConstants.H2_FILE_EXT) ? envDbPath : envDbPath + JACGConstants.H2_FILE_EXT;
        File envDbFile = new File(fileName);
        if (!envDbFile.isFile()) {
            return null;
        }
        String cacheKey = envDbFile.getCanonicalPath();
        long lastModified = envDbFile.lastModified();
        long length = envDbFile.length();
        CachedEnvClassNames cached = ENV_CLASS_NAME_CACHE.get(cacheKey);
        if (cached != null && cached.lastModified == lastModified && cached.length == length) {
            logger.info("环境库类名缓存命中 {}，类数 {}", cacheKey, cached.classNames.size());
            return cached.classNames;
        }

        long startTime = System.currentTimeMillis();
        Set<String> classNameSet = new java.util.HashSet<>(1 << 15);
        String url = "jdbc:h2:file:" + envDbPath
                + ";MODE=MySQL;DATABASE_TO_LOWER=TRUE;CASE_INSENSITIVE_IDENTIFIERS=TRUE"
                + ";INIT=CREATE SCHEMA IF NOT EXISTS jacg\\;SET SCHEMA jacg;ACCESS_MODE_DATA=r";
        try (java.sql.Connection connection = java.sql.DriverManager.getConnection(url, "", "");
             java.sql.Statement statement = connection.createStatement();
             java.sql.ResultSet resultSetDb = statement.executeQuery("select " + DC.CI_CLASS_NAME + " from "
                    + DbTableInfoEnum.DTIE_CLASS_INFO.getTableName("", ""))) {
            while (resultSetDb.next()) {
                classNameSet.add(resultSetDb.getString(1));
            }
        }
        Set<String> resultSet = Collections.unmodifiableSet(classNameSet);
        if (ENV_CLASS_NAME_CACHE.size() >= ENV_CLASS_NAME_CACHE_MAX_SIZE) {
            ENV_CLASS_NAME_CACHE.clear();
        }
        ENV_CLASS_NAME_CACHE.put(cacheKey, new CachedEnvClassNames(lastModified, length, resultSet));
        logger.info("加载环境库类名 {} 个，耗时 {}ms {}", resultSet.size(), System.currentTimeMillis() - startTime, cacheKey);
        return resultSet;
    }

    private static class CachedEnvClassNames {
        private final long lastModified;
        private final long length;
        private final Set<String> classNames;

        private CachedEnvClassNames(long lastModified, long length, Set<String> classNames) {
            this.lastModified = lastModified;
            this.length = length;
            this.classNames = classNames;
        }
    }

    private Map<Integer, String> loadJarFullPathMap() throws Exception {
        Map<Integer, String> resultMap = new HashMap<>();
        File file = new File(parserOutputDir, "jar_info.txt");
        if (!file.isFile()) {
            return resultMap;
        }
        forEachLine(file, line -> {
            String[] columns = line.split(FLAG_TAB, -1);
            if (columns.length >= 3 && "J".equals(columns[0])) {
                resultMap.put(Integer.parseInt(columns[1]), columns[2]);
            }
        });
        return resultMap;
    }

    // 完整类名 → {jarNum, classPathInJar, hash}
    private Map<String, String[]> loadClassInfoMap() throws Exception {
        Map<String, String[]> resultMap = new HashMap<>();
        File file = new File(parserOutputDir, "class_info.txt");
        if (!file.isFile()) {
            return resultMap;
        }
        forEachLine(file, line -> {
            String[] columns = line.split(FLAG_TAB, -1);
            if (columns.length >= 5) {
                resultMap.put(columns[0], new String[]{columns[3], columns[4], columns[2]});
            }
        });
        return resultMap;
    }

    // 类名 → @ConditionalOnClass 值列表（value/name，含外部类在生成时合并）
    private Map<String, List<String>> loadConditionalOnClass() throws Exception {
        Map<String, List<String>> resultMap = new HashMap<>();
        File file = new File(parserOutputDir, "class_annotation.txt");
        if (!file.isFile()) {
            return resultMap;
        }
        forEachLine(file, line -> {
            String[] columns = line.split(FLAG_TAB, -1);
            if (columns.length < 5 || !columns[1].endsWith(".ConditionalOnClass")) {
                return;
            }
            if (!"value".equals(columns[2]) && !"name".equals(columns[2])) {
                return;
            }
            List<String> valueList = parseListStringValue(columns[4]);
            if (!valueList.isEmpty()) {
                resultMap.computeIfAbsent(columns[0], k -> new ArrayList<>()).addAll(valueList);
            }
        });
        return resultMap;
    }

    private String genConditionalOnClassValue(Map<String, List<String>> conditionalMap, String className) {
        List<String> valueList = new ArrayList<>();
        String current = className;
        while (current != null) {
            List<String> classValueList = conditionalMap.get(current);
            if (classValueList != null) {
                valueList.addAll(classValueList);
            }
            int idx = current.lastIndexOf('$');
            current = idx > 0 ? current.substring(0, idx) : null;
        }
        return valueList.isEmpty() ? "" : String.join(",", valueList);
    }

    private List<String> parseListStringValue(String value) {
        List<String> resultList = new ArrayList<>();
        if (value == null) {
            return resultList;
        }
        String trimmed = value.trim();
        if (trimmed.startsWith("[")) {
            trimmed = trimmed.substring(1);
        }
        if (trimmed.endsWith("]")) {
            trimmed = trimmed.substring(0, trimmed.length() - 1);
        }
        if (trimmed.isEmpty()) {
            return resultList;
        }
        for (String item : trimmed.split(",")) {
            String text = item.trim();
            if (text.length() >= 2 && text.startsWith("\"") && text.endsWith("\"")) {
                text = text.substring(1, text.length() - 1);
            }
            if (!text.isEmpty()) {
                resultList.add(text);
            }
        }
        return resultList;
    }

    private static void forEachLine(File file, LineConsumer lineConsumer) throws Exception {
        try (BufferedReader reader = Files.newBufferedReader(file.toPath(), StandardCharsets.UTF_8)) {
            String line;
            while ((line = reader.readLine()) != null) {
                lineConsumer.accept(line);
            }
        }
    }

    private int parseInt(String value) {
        try {
            return Integer.parseInt(value);
        } catch (Exception e) {
            return -1;
        }
    }

    @FunctionalInterface
    private interface LineConsumer {
        void accept(String line) throws Exception;
    }

    private void writeSkipCompiledProjectStat(int skippedNum) throws Exception {
        File file = new File(resultDirPath, "0.跳过项目编译jar统计.md");
        String content = "# 跳过项目编译 jar 统计\n\n" +
                "- 表达式：`_jacg_jar_compatibility/skip_compiled_project_scope.av`\n" +
                "- 跳过 class_reference 行数：" + skippedNum + "\n" +
                "- 说明：只跳过命中类的引用发起记录；被引用类存在性检查、项目类范围不变。\n";
        Files.write(file.toPath(), content.getBytes(StandardCharsets.UTF_8));
    }
}