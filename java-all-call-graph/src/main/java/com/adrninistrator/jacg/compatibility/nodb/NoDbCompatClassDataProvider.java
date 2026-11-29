package com.adrninistrator.jacg.compatibility.nodb;

import com.adrninistrator.jacg.compatibility.JarKindEnum;
import com.adrninistrator.jacg.compatibility.ProjectClassExpression;
import com.adrninistrator.jacg.compatibility.ProjectClassJudge;
import com.adrninistrator.jacg.compatibility.handler.CompatClassDataProvider;
import com.adrninistrator.jacg.dto.compatibility.ClassJarInfo;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.BufferedReader;
import java.io.File;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.util.ArrayList;
import java.util.Collection;
import java.util.HashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * 基于方法级解析产物的类级数据源（2026-11-07）
 * <p>
 * 替代 class-only H2 为 Triage/分析包提供：
 * - class_info/jar_info：类 jar 归属
 * - class_reference：被引用面、项目类引用面
 * - class_name 语义：唯一类名（简单名；同名类用完整名）
 * <p>
 * 291 jar 实测：类 83k、引用行 793k，加载与统计约数秒；结果与 DB 路径逐项一致（见 runlocal 验证）。
 *
 * @author adrninistrator
 * @date 2026/11/7
 */
public class NoDbCompatClassDataProvider implements CompatClassDataProvider {
    private static final Logger logger = LoggerFactory.getLogger(NoDbCompatClassDataProvider.class);

    private static final String FLAG_TAB = "\t";

    private final File parserOutputDir;

    // jar 序号 → jar 信息
    private final Map<Integer, JarEntry> jarEntryMap = new HashMap<>(512);

    // 项目类范围表达式（为空时使用内置结构识别）
    private ProjectClassExpression projectClassExpression;

    public void setProjectClassExpression(ProjectClassExpression projectClassExpression) {
        this.projectClassExpression = projectClassExpression;
    }

    // 完整类名 → 类信息
    private final Map<String, ClassEntry> classEntryMap = new HashMap<>(1 << 17);

    // 唯一类名 → 类信息
    private final Map<String, ClassEntry> uniqueClassEntryMap = new HashMap<>(1 << 17);

    // 简单类名 → 完整类名集合（class_name 表语义：class_info + class_reference）
    private final Map<String, Set<String>> simpleToFullMap = new HashMap<>(1 << 17);

    // 被引用类唯一类名 → class_reference 行数
    private final Map<String, Integer> refCountByUniqueName = new HashMap<>(1 << 17);

    // 引用方前缀 → (被引用类完整名 → 行数)，按组织内部包前缀缓存（避免每次查询重复扫描 class_reference）
    private final Map<String, Map<String, Integer>> erPrefixEeCountCache = new HashMap<>();

    private boolean loaded = false;

    public NoDbCompatClassDataProvider(File parserOutputDir) {
        this.parserOutputDir = parserOutputDir;
    }

    public synchronized void load() throws Exception {
        if (loaded) {
            return;
        }
        long start = System.currentTimeMillis();
        loadJarInfo();
        loadClassInfo();
        loadSimpleToFullFromReferences();
        loadRefCounts();
        // 唯一类名映射需在 simpleToFullMap 完整后构建
        for (ClassEntry classEntry : classEntryMap.values()) {
            String uniqueName = genUniqueName(classEntry.fullClassName);
            uniqueClassEntryMap.putIfAbsent(uniqueName, classEntry);
        }
        loaded = true;
        logger.info("无主库类级数据源加载完成：类 {} 个，唯一类名 {} 个，引用行 {} 个，耗时 {}ms",
                classEntryMap.size(), uniqueClassEntryMap.size(),
                refCountByUniqueName.values().stream().mapToInt(Integer::intValue).sum(),
                System.currentTimeMillis() - start);
    }

    @Override
    public Map<String, JarKindEnum> queryClassJarKindList(List<String> classNames) {
        Map<String, JarKindEnum> resultMap = new HashMap<>(classNames == null ? 0 : classNames.size() * 2);
        if (classNames == null || classNames.isEmpty()) {
            return resultMap;
        }
        Map<String, JarKindEnum> classNameKindMap = new HashMap<>();
        for (String className : classNames) {
            ClassEntry classEntry = findClassEntry(className);
            if (classEntry != null) {
                JarKindEnum kind = classEntry.jarEntry == null ? JarKindEnum.UNKNOWN
                        : ProjectClassJudge.judgeJarKindWithExpression(classEntry.jarEntry.jarType, classEntry.jarEntry.jarFullPath,
                        classEntry.jarEntry.innerJarPath, classEntry.classPath, classEntry.fullClassName,
                        projectClassExpression);
                classNameKindMap.put(classEntry.fullClassName, kind);
                classNameKindMap.put(genUniqueName(classEntry.fullClassName), kind);
            }
        }
        for (String className : classNames) {
            JarKindEnum kind = classNameKindMap.get(className);
            resultMap.put(className, kind != null ? kind : JarKindEnum.UNKNOWN);
        }
        return resultMap;
    }

    @Override
    public List<ClassJarInfo> queryClassJarInfoList(List<String> classNames) {
        List<ClassJarInfo> resultList = new ArrayList<>();
        if (classNames == null || classNames.isEmpty()) {
            return resultList;
        }
        for (String className : classNames) {
            ClassEntry classEntry = findClassEntry(className);
            if (classEntry == null) {
                continue;
            }
            JarEntry jarEntry = classEntry.jarEntry;
            resultList.add(new ClassJarInfo(classEntry.fullClassName, genUniqueName(classEntry.fullClassName),
                    classEntry.jarNum, jarEntry == null ? null : jarEntry.jarFullPath,
                    jarEntry == null ? null : jarEntry.jarFileName,
                    jarEntry == null ? null : jarEntry.jarType,
                    jarEntry == null ? null : jarEntry.innerJarPath,
                    classEntry.classPath));
        }
        return resultList;
    }

    @Override
    public synchronized long countClassReferences(String erClassNameLike, String eeClassNameLike) {
        String erPrefix = likeToPrefix(erClassNameLike);
        String eePrefix = likeToPrefix(eeClassNameLike);
        if (erPrefix == null || eePrefix == null) {
            logger.warn("暂不支持的 LIKE 模式 {} {}", erClassNameLike, eeClassNameLike);
            return 0L;
        }
        Map<String, Integer> eeCountMap = erPrefixEeCountCache.get(erPrefix);
        if (eeCountMap == null) {
            eeCountMap = computeEeCountMap(erPrefix);
            erPrefixEeCountCache.put(erPrefix, eeCountMap);
        }
        long count = 0L;
        for (Map.Entry<String, Integer> entry : eeCountMap.entrySet()) {
            if (entry.getKey().startsWith(eePrefix)) {
                count += entry.getValue();
            }
        }
        return count;
    }

    // 一次扫描 class_reference，统计指定引用方前缀下各被引用类的行数
    private Map<String, Integer> computeEeCountMap(String erPrefix) {
        Map<String, Integer> resultMap = new HashMap<>(1 << 14);
        File file = new File(parserOutputDir, "class_reference.txt");
        if (!file.isFile()) {
            return resultMap;
        }
        try {
            forEachLine(file, line -> {
                String[] columns = line.split(FLAG_TAB, -1);
                if (columns.length < 2) {
                    return;
                }
                if (columns[0].startsWith(erPrefix)) {
                    resultMap.merge(columns[1], 1, Integer::sum);
                }
            });
        } catch (Exception e) {
            logger.error("统计类引用关系失败", e);
        }
        return resultMap;
    }

    @Override
    public long countReferencingClassesBySimpleClassNames(Collection<String> referencedSimpleClassNames) {
        if (referencedSimpleClassNames == null || referencedSimpleClassNames.isEmpty()) {
            return 0L;
        }
        long total = 0L;
        for (String uniqueName : referencedSimpleClassNames) {
            total += refCountByUniqueName.getOrDefault(uniqueName, 0);
        }
        return total;
    }

    @Override
    public String querySimpleClassName(String className) {
        return genUniqueName(className);
    }

    @Override
    public List<String> queryAllJarFullPathList() {
        // 去重：JIJ 的 jarFullPath 是外层 jar 路径，可能与 J 行重复；R/PJ/FJ 为解析产物，不是输入 jar
        Set<String> resultSet = new LinkedHashSet<>(jarEntryMap.size());
        for (JarEntry jarEntry : jarEntryMap.values()) {
            if ("R".equals(jarEntry.jarType) || "PJ".equals(jarEntry.jarType) || "FJ".equals(jarEntry.jarType)) {
                continue;
            }
            if (StringUtils.isNotBlank(jarEntry.jarFullPath)) {
                resultSet.add(jarEntry.jarFullPath);
            }
        }
        return new ArrayList<>(resultSet);
    }

    // ---------------- 加载 ----------------

    private void loadJarInfo() throws Exception {
        File file = new File(parserOutputDir, "jar_info.txt");
        if (!file.isFile()) {
            return;
        }
        forEachLine(file, line -> {
            String[] columns = line.split(FLAG_TAB, -1);
            if (columns.length >= 3) {
                // 全部类型（J/D/JIJ/FJ）均保留：war/spring boot 的内嵌依赖需要按类型与 innerJarPath 判定
                int jarNum = Integer.parseInt(columns[1]);
                String jarFullPath = columns[2];
                String innerJarPath = columns.length > 3 ? columns[3] : "";
                jarEntryMap.put(jarNum, new JarEntry(jarNum, columns[0], jarFullPath, innerJarPath,
                        genJarFileName(jarFullPath)));
            }
        });
    }

    private void loadClassInfo() throws Exception {
        for (String fileName : new String[]{"class_info.txt", "dup_class_info.txt"}) {
            File file = new File(parserOutputDir, fileName);
            if (!file.isFile()) {
                continue;
            }
            forEachLine(file, line -> {
                String[] columns = line.split(FLAG_TAB, -1);
                if (columns.length < 5) {
                    return;
                }
                String fullClassName = columns[0];
                int jarNum = parseInt(columns[3]);
                String classPath = columns[4];
                ClassEntry classEntry = new ClassEntry(fullClassName, jarNum, classPath, jarEntryMap.get(jarNum));
                classEntryMap.putIfAbsent(fullClassName, classEntry);
                addSimpleToFull(fullClassName);
            });
        }
    }

    // class_name 表语义：class_info + class_reference（含仅被引用的缺失类）
    private void loadSimpleToFullFromReferences() throws Exception {
        for (String fileName : new String[]{"class_reference.txt", "dup_class_reference.txt"}) {
            File file = new File(parserOutputDir, fileName);
            if (!file.isFile()) {
                continue;
            }
            forEachLine(file, line -> {
                String[] columns = line.split(FLAG_TAB, -1);
                if (columns.length < 2) {
                    return;
                }
                if (!columns[0].isEmpty()) {
                    addSimpleToFull(columns[0]);
                }
                if (!columns[1].isEmpty()) {
                    addSimpleToFull(columns[1]);
                }
            });
        }
    }

    private void loadRefCounts() throws Exception {
        File file = new File(parserOutputDir, "class_reference.txt");
        if (!file.isFile()) {
            return;
        }
        forEachLine(file, line -> {
            String[] columns = line.split(FLAG_TAB, -1);
            if (columns.length < 2 || columns[1].isEmpty()) {
                return;
            }
            refCountByUniqueName.merge(genUniqueName(columns[1]), 1, Integer::sum);
        });
    }

    // ---------------- 工具 ----------------

    private ClassEntry findClassEntry(String className) {
        ClassEntry classEntry = classEntryMap.get(className);
        if (classEntry != null) {
            return classEntry;
        }
        return uniqueClassEntryMap.get(className);
    }

    private void addSimpleToFull(String fullClassName) {
        String simpleName = StringUtils.substringAfterLast(fullClassName, ".");
        simpleToFullMap.computeIfAbsent(simpleName, k -> new LinkedHashSet<>()).add(fullClassName);
    }

    private String genUniqueName(String fullClassName) {
        if (fullClassName == null) {
            return null;
        }
        String simpleName = StringUtils.substringAfterLast(fullClassName, ".");
        Set<String> fullSet = simpleToFullMap.get(simpleName);
        if (fullSet != null && fullSet.size() > 1) {
            return fullClassName;
        }
        return simpleName;
    }

    // 仅支持 pack 使用的“前缀%”形式
    private String likeToPrefix(String likePattern) {
        if (likePattern == null) {
            return null;
        }
        if (!likePattern.endsWith("%") || likePattern.indexOf('%') != likePattern.length() - 1) {
            return null;
        }
        return likePattern.substring(0, likePattern.length() - 1);
    }

    private String genJarFileName(String jarFullPath) {
        if (jarFullPath == null) {
            return null;
        }
        String normalized = jarFullPath.replace('\\', '/');
        int idx = normalized.lastIndexOf('/');
        return idx >= 0 ? normalized.substring(idx + 1) : normalized;
    }

    private int parseInt(String value) {
        try {
            return Integer.parseInt(value);
        } catch (Exception e) {
            return -1;
        }
    }

    private static void forEachLine(File file, LineConsumer lineConsumer) throws Exception {
        try (BufferedReader reader = Files.newBufferedReader(file.toPath(), StandardCharsets.UTF_8)) {
            String line;
            while ((line = reader.readLine()) != null) {
                lineConsumer.accept(line);
            }
        }
    }

    @FunctionalInterface
    private interface LineConsumer {
        void accept(String line) throws Exception;
    }

    private static class JarEntry {
        private final int jarNum;
        private final String jarType;
        private final String jarFullPath;
        private final String innerJarPath;
        private final String jarFileName;

        private JarEntry(int jarNum, String jarType, String jarFullPath, String innerJarPath, String jarFileName) {
            this.jarNum = jarNum;
            this.jarType = jarType;
            this.jarFullPath = jarFullPath;
            this.innerJarPath = innerJarPath;
            this.jarFileName = jarFileName;
        }
    }

    private static class ClassEntry {
        private final String fullClassName;
        private final int jarNum;
        private final String classPath;
        private final JarEntry jarEntry;

        private ClassEntry(String fullClassName, int jarNum, String classPath, JarEntry jarEntry) {
            this.fullClassName = fullClassName;
            this.jarNum = jarNum;
            this.classPath = classPath;
            this.jarEntry = jarEntry;
        }
    }
}