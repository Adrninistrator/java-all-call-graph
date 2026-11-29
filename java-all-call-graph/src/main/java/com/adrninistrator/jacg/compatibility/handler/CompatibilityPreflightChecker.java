package com.adrninistrator.jacg.compatibility.handler;

import com.adrninistrator.jacg.common.JACGConstants;
import com.adrninistrator.jacg.compatibility.CompatNoDbModeEnum;
import com.adrninistrator.jacg.compatibility.archive.CompatPackagePathResolver;
import com.adrninistrator.jacg.compatibility.archive.JarDirInfo;
import com.adrninistrator.jacg.compatibility.runner.CompatAnalysisPackGenerator;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.conf.enums.ConfigCompatKeyEnum;
import com.adrninistrator.jacg.conf.enums.ConfigDbKeyEnum;
import com.adrninistrator.jacg.conf.enums.OtherConfigFileUseListEnum;
import com.adrninistrator.jacg.dto.compatibility.CompatPreflightCheckItem;
import com.adrninistrator.jacg.dto.compatibility.CompatPreflightCode;
import com.adrninistrator.jacg.el.enums.ElConfigEnum;
import com.adrninistrator.jacg.el.manager.ElManager;
import com.adrninistrator.javacg2.conf.JavaCG2ConfigureWrapper;
import com.adrninistrator.javacg2.conf.enums.JavaCG2OtherConfigFileUseListEnum;
import com.adrninistrator.javacg2.util.JavaCG2Util;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.File;
import java.io.IOException;
import java.nio.channels.FileChannel;
import java.nio.channels.FileLock;
import java.nio.channels.OverlappingFileLockException;
import java.nio.file.StandardOpenOption;
import java.util.ArrayList;
import java.util.List;

/**
 * @author adrninistrator
 * @date 2026/8/16
 * @description: 兼容性检查执行前体检器（防呆）
 * 在执行兼容性检查前对配置与环境做逐项体检，输出 fail/warn 检查项：
 * jar_dir 可达性与 jar 计数、主库 H2 锁占用、环境库可达性、内嵌容器与独立容器库的假阴性组合、
 * focus EL 误配（全量分析时不应配置）、工具能力类探测
 */
public class CompatibilityPreflightChecker {
    private static final Logger logger = LoggerFactory.getLogger(CompatibilityPreflightChecker.class);

    // 能力类探测清单（检查 jar 内是否具备兼容性分析所需的类，防止使用过期工具包执行）
    private static final String[] CAPABILITY_CLASS_NAMES = new String[]{
            "com.adrninistrator.jacg.compatibility.CompatibilityRecordClassifier",
            "com.adrninistrator.jacg.compatibility.runner.RunnerJarCompatibilityCheckFast",
            "com.adrninistrator.jacg.compatibility.runner.RunnerJarCompatibilityCheckTriage",
            "com.adrninistrator.jacg.compatibility.runner.CompatAnalysisPackGenerator",
            "com.adrninistrator.jacg.compatibility.handler.CompatibilityEvidenceHandler"
    };

    private final JavaCG2ConfigureWrapper javaCG2ConfigureWrapper;
    private final ConfigureWrapper configureWrapper;

    // 是否检查jar_dir（false：调用方不解析jar的场景，如完整模式）
    private final boolean checkJarDir;

    // 是否检查项目级配置（false：无 projectId 的输入路径预检，跳过主库锁/环境库/容器组合/focus/no-db/基线）
    private final boolean checkProjectConfig;

    // 同 JVM 持有 H2 锁时是否降为 WARN（外部预检使用；真实检查保持 false，保留明确的 FAIL 诊断）
    private final boolean sameJvmLockAsWarn;

    public CompatibilityPreflightChecker(JavaCG2ConfigureWrapper javaCG2ConfigureWrapper, ConfigureWrapper configureWrapper) {
        this(javaCG2ConfigureWrapper, configureWrapper, true);
    }

    /**
     * @param checkJarDir 是否检查jar_dir（调用方不解析jar时传false跳过该项）
     */
    public CompatibilityPreflightChecker(JavaCG2ConfigureWrapper javaCG2ConfigureWrapper, ConfigureWrapper configureWrapper, boolean checkJarDir) {
        this(javaCG2ConfigureWrapper, configureWrapper, checkJarDir, true);
    }

    /**
     * @param checkJarDir        是否检查jar_dir（调用方不解析jar时传false跳过该项）
     * @param checkProjectConfig 是否检查项目级配置（false：无项目配置的输入路径预检）
     */
    public CompatibilityPreflightChecker(JavaCG2ConfigureWrapper javaCG2ConfigureWrapper, ConfigureWrapper configureWrapper,
                                         boolean checkJarDir, boolean checkProjectConfig) {
        this(javaCG2ConfigureWrapper, configureWrapper, checkJarDir, checkProjectConfig, false);
    }

    /**
     * @param checkJarDir        是否检查jar_dir（调用方不解析jar时传false跳过该项）
     * @param checkProjectConfig 是否检查项目级配置（false：无项目配置的输入路径预检）
     * @param sameJvmLockAsWarn  同 JVM 持有 H2 锁时是否降为 WARN（外部预检使用）
     */
    public CompatibilityPreflightChecker(JavaCG2ConfigureWrapper javaCG2ConfigureWrapper, ConfigureWrapper configureWrapper,
                                         boolean checkJarDir, boolean checkProjectConfig, boolean sameJvmLockAsWarn) {
        this.javaCG2ConfigureWrapper = javaCG2ConfigureWrapper;
        this.configureWrapper = configureWrapper;
        this.checkJarDir = checkJarDir;
        this.checkProjectConfig = checkProjectConfig;
        this.sameJvmLockAsWarn = sameJvmLockAsWarn;
    }

    /**
     * 执行全部体检项
     *
     * @return 检查项结果列表（含 PASS/WARN/FAIL）
     */
    public List<CompatPreflightCheckItem> check() {
        List<CompatPreflightCheckItem> itemList = new ArrayList<>();
        itemList.add(checkJarDir());
        if (checkProjectConfig) {
            itemList.add(checkMainDbLock());
            itemList.addAll(checkEnvDbs());
            itemList.addAll(checkEmbeddedContainerMismatch());
            itemList.add(checkFocusExpression());
            itemList.add(checkNoDbMode());
            itemList.add(checkBaselineConfig());
        }
        itemList.add(checkCapabilityClasses());
        for (CompatPreflightCheckItem item : itemList) {
            logger.info("体检项 {}", item);
        }
        return itemList;
    }

    /**
     * 判断体检结果是否整体通过（无 FAIL 项）
     *
     * @param itemList 检查项结果列表
     * @return true: 无 FAIL 项
     */
    public static boolean isAllPass(List<CompatPreflightCheckItem> itemList) {
        for (CompatPreflightCheckItem item : itemList) {
            if (item.getStatus() == CompatPreflightCheckItem.StatusEnum.FAIL) {
                return false;
            }
        }
        return true;
    }

    // jar_dir 路径存在性与 jar 计数（checkJarDir=false 时跳过：调用方不解析jar的场景，如完整模式）
    private CompatPreflightCheckItem checkJarDir() {
        String itemName = "jar_dir 路径与 jar 计数";
        if (!this.checkJarDir) {
            return CompatPreflightCheckItem.pass(itemName, "跳过（当前流程不解析jar）");
        }
        List<String> jarDirPathList = javaCG2ConfigureWrapper.getOtherConfigList(JavaCG2OtherConfigFileUseListEnum.OCFULE_JAR_DIR);
        if (JavaCG2Util.isCollectionEmpty(jarDirPathList)) {
            return CompatPreflightCheckItem.fail(itemName, CompatPreflightCode.PREFLIGHT_NO_JAR,
                    "未配置 jar_dir", "在 jar_dir.properties 中配置待分析的 jar 文件或目录");
        }
        int jarNum = 0;
        List<String> missingPathList = new ArrayList<>();
        List<JarDirInfo> detectedJarDirs = new ArrayList<>();
        for (String jarDirPath : jarDirPathList) {
            File file = new File(jarDirPath);
            if (!file.exists()) {
                missingPathList.add(jarDirPath);
                continue;
            }
            if (file.isFile()) {
                if (CompatPackagePathResolver.isJarLikeFile(file)) {
                    jarNum++;
                }
                continue;
            }
            // 目录：按实际 jar 子目录统计，供“根目录无 jar、子目录有 jar”的失败提示使用
            List<JarDirInfo> jarDirInfoList = CompatPackagePathResolver.resolveJarDirs(file, null);
            detectedJarDirs.addAll(jarDirInfoList);
            for (JarDirInfo jarDirInfo : jarDirInfoList) {
                jarNum += jarDirInfo.getJarCount();
            }
        }
        if (!missingPathList.isEmpty()) {
            return CompatPreflightCheckItem.fail(itemName, CompatPreflightCode.PREFLIGHT_NO_JAR,
                    "以下配置的路径不存在: " + StringUtils.join(missingPathList, " "),
                    "修正 jar_dir.properties 中的路径");
        }
        if (jarNum == 0) {
            String detectedText = genJarDirText(detectedJarDirs);
            String suggestion = detectedJarDirs.isEmpty()
                    ? "确认待分析的 jar 已放入配置的目录"
                    : "将 jar_dir 改为检测到的含 jar 目录: " + StringUtils.join(
                    detectedJarDirs.stream().map(JarDirInfo::getPath).toArray(), "，");
            return CompatPreflightCheckItem.fail(itemName, CompatPreflightCode.PREFLIGHT_NO_JAR,
                    "jar_dir 配置的路径中没有 jar 文件: " + StringUtils.join(jarDirPathList, " ")
                            + (detectedText.isEmpty() ? "" : "；检测到含 jar 子目录: " + detectedText),
                    suggestion);
        }
        return CompatPreflightCheckItem.pass(itemName, "jar 数量 " + jarNum + genJarDirText(detectedJarDirs));
    }

    private String genJarDirText(List<JarDirInfo> jarDirInfoList) {
        if (jarDirInfoList == null || jarDirInfoList.isEmpty()) {
            return "";
        }
        List<String> textList = new ArrayList<>();
        for (JarDirInfo jarDirInfo : jarDirInfoList) {
            textList.add(new File(jarDirInfo.getPath()).getName() + ":" + jarDirInfo.getJarCount());
        }
        return "（" + StringUtils.join(textList, "，") + "）";
    }

    // 主库 H2 文件锁占用
    private CompatPreflightCheckItem checkMainDbLock() {
        String itemName = "主库 H2 文件锁";
        if (!Boolean.TRUE.equals(configureWrapper.getMainConfig(ConfigDbKeyEnum.CDKE_DB_USE_H2))) {
            return CompatPreflightCheckItem.pass(itemName, "未使用 H2 数据库，不检查");
        }
        String h2DbFilePath = configureWrapper.getMainConfig(ConfigDbKeyEnum.CDKE_DB_H2_FILE_PATH);
        File h2DbFile = new File(h2DbFilePath + (h2DbFilePath.endsWith(JACGConstants.H2_FILE_EXT) ? "" : JACGConstants.H2_FILE_EXT));
        if (!h2DbFile.exists()) {
            return CompatPreflightCheckItem.pass(itemName, "H2 库文件不存在（将新建） " + h2DbFile.getAbsolutePath());
        }
        try (FileChannel fileChannel = FileChannel.open(h2DbFile.toPath(), StandardOpenOption.WRITE);
             FileLock ignored = fileChannel.tryLock()) {
            if (ignored == null) {
                return CompatPreflightCheckItem.fail(itemName, CompatPreflightCode.PREFLIGHT_DB_LOCK,
                        "H2 库文件被其他进程占用 " + h2DbFile.getAbsolutePath(),
                        "停掉占用进程（如正在执行的检查/查询）后重试");
            }
            return CompatPreflightCheckItem.pass(itemName, "H2 库文件可写 " + h2DbFile.getAbsolutePath());
        } catch (OverlappingFileLockException e) {
            if (sameJvmLockAsWarn) {
                return CompatPreflightCheckItem.warn(itemName, CompatPreflightCode.PREFLIGHT_DB_LOCK,
                        "H2 库文件被当前 JVM 占用（可能由服务自身持有） " + h2DbFile.getAbsolutePath(),
                        "确认服务不会长期持有该 H2；若正在执行检查，请等待完成后再试");
            }
            return CompatPreflightCheckItem.fail(itemName, CompatPreflightCode.PREFLIGHT_DB_LOCK,
                        "H2 库文件被占用（当前 JVM 内） " + h2DbFile.getAbsolutePath(),
                    "关闭当前 JVM 中未关闭的数据源后重试");
        } catch (IOException e) {
            return CompatPreflightCheckItem.fail(itemName, CompatPreflightCode.PREFLIGHT_DB_LOCK,
                        "H2 库文件检查失败 " + h2DbFile.getAbsolutePath() + " " + e.getMessage(),
                    "检查文件权限");
        }
    }

    // 环境库可达性
    private List<CompatPreflightCheckItem> checkEnvDbs() {
        List<CompatPreflightCheckItem> itemList = new ArrayList<>();
        List<String> envDbPathList = configureWrapper.getOtherConfigList(OtherConfigFileUseListEnum.OCFULE_COMPATIBILITY_OTHER_H2_DB_PATH);
        if (JavaCG2Util.isCollectionEmpty(envDbPathList)) {
            itemList.add(CompatPreflightCheckItem.warn("环境库可达性", "未配置环境库（other_h2_db_path.properties 为空）",
                    "目标环境存在性判定将不可用，按 02 使用说明生成并配置环境库（JDK 库放最后）"));
            return itemList;
        }
        for (String envDbPath : envDbPathList) {
            File envDbFile = new File(envDbPath + (envDbPath.endsWith(JACGConstants.H2_FILE_EXT) ? "" : JACGConstants.H2_FILE_EXT));
            if (envDbFile.isFile()) {
                itemList.add(CompatPreflightCheckItem.pass("环境库可达性 " + envDbPath, "环境库文件存在"));
            } else {
                itemList.add(CompatPreflightCheckItem.fail("环境库可达性 " + envDbPath, CompatPreflightCode.PREFLIGHT_JDK_ENV,
                        "环境库文件不存在 " + envDbFile.getAbsolutePath(),
                        "重新生成环境库或修正 other_h2_db_path.properties 中的路径"));
            }
        }
        return itemList;
    }

    // 内嵌容器与独立容器库的假阴性组合（环境库与运行容器形态不一致会遮蔽缺失类）
    private List<CompatPreflightCheckItem> checkEmbeddedContainerMismatch() {
        List<CompatPreflightCheckItem> itemList = new ArrayList<>();
        // 收集 jar_dir 中的 jar 文件名
        List<String> jarFileNameList = new ArrayList<>();
        List<String> jarDirPathList = javaCG2ConfigureWrapper.getOtherConfigList(JavaCG2OtherConfigFileUseListEnum.OCFULE_JAR_DIR);
        if (!JavaCG2Util.isCollectionEmpty(jarDirPathList)) {
            for (String jarDirPath : jarDirPathList) {
                File file = new File(jarDirPath);
                if (file.isFile()) {
                    jarFileNameList.add(file.getName());
                } else if (file.isDirectory()) {
                    File[] jarFiles = file.listFiles((dir, name) -> name.endsWith(".jar"));
                    if (jarFiles != null) {
                        for (File jarFile : jarFiles) {
                            jarFileNameList.add(jarFile.getName());
                        }
                    }
                }
            }
        }
        boolean hasTomcatEmbed = jarFileNameList.stream().anyMatch(name -> name.contains("tomcat-embed"));
        boolean hasJetty = jarFileNameList.stream().anyMatch(name -> name.startsWith("jetty-"));

        List<String> envDbPathList = configureWrapper.getOtherConfigList(OtherConfigFileUseListEnum.OCFULE_COMPATIBILITY_OTHER_H2_DB_PATH);
        if (JavaCG2Util.isCollectionEmpty(envDbPathList)) {
            return itemList;
        }
        for (String envDbPath : envDbPathList) {
            String lowerPath = envDbPath.toLowerCase();
            if (hasTomcatEmbed && lowerPath.contains("tomcat") && !lowerPath.contains("embed")) {
                itemList.add(CompatPreflightCheckItem.fail("环境库组合（内嵌容器假阴性）", CompatPreflightCode.PREFLIGHT_CONTAINER_MISMATCH,
                        "jar_dir 包含内嵌容器（tomcat-embed），但环境库使用了独立 Tomcat 库: " + envDbPath,
                        "应用实际运行容器为内嵌 Tomcat，应把内嵌容器 jar（或应用 lib 目录）作为环境库，独立 Tomcat 库会遮蔽缺失类"));
            }
            if (hasJetty && lowerPath.contains("tomcat")) {
                itemList.add(CompatPreflightCheckItem.warn("环境库组合（容器形态可能不一致）", CompatPreflightCode.PREFLIGHT_CONTAINER_MISMATCH,
                        "jar_dir 包含 jetty，但环境库包含 Tomcat 库: " + envDbPath,
                        "确认应用实际运行容器；若以 jetty 运行，应换用 jetty 相关环境库"));
            }
        }
        return itemList;
    }

    // focus EL 误配（全量分析时配置 focus 会滤掉链非空的库内部记录）
    private CompatPreflightCheckItem checkFocusExpression() {
        String itemName = "focus EL 配置";
        try (ElManager elManager = new ElManager(configureWrapper, ElConfigEnum.values(), System.getProperty("user.dir"))) {
            if (elManager.checkExistsJCCFocusExpression()) {
                return CompatPreflightCheckItem.warn(itemName, CompatPreflightCode.PREFLIGHT_FOCUS_EXPR,
                        "已配置关注范围表达式（compatibility_check_focus_class_reference.av）",
                        "全量分析时请清空 focus 表达式——它会把链非空但不在关注范围内的库内部记录过滤掉，造成漏判");
            }
        } catch (Exception e) {
            return CompatPreflightCheckItem.warn(itemName, CompatPreflightCode.PREFLIGHT_FOCUS_EXPR,
                    "focus 表达式检查失败: " + e.getMessage(),
                    "检查 compatibility_check_focus_class_reference.av 表达式是否正确");
        }
        return CompatPreflightCheckItem.pass(itemName, "未配置 focus 表达式（全量关注）");
    }

    // 无主库模式配置值合法性（拼写错误会静默回退 nodb）
    private CompatPreflightCheckItem checkNoDbMode() {
        String itemName = "无主库模式配置";
        String modeValue = configureWrapper.getMainConfig(ConfigCompatKeyEnum.CKE_COMPAT_NODB_MODE);
        if (StringUtils.isBlank(modeValue)) {
            return CompatPreflightCheckItem.pass(itemName, "未配置，使用默认 " + CompatNoDbModeEnum.NODB.getMode());
        }
        CompatNoDbModeEnum mode = CompatNoDbModeEnum.parseOrNull(modeValue);
        if (mode == null) {
            return CompatPreflightCheckItem.warn(itemName, CompatPreflightCode.PREFLIGHT_NODB_MODE,
                    "配置值无法识别 " + modeValue + "，将按默认 " + CompatNoDbModeEnum.NODB.getMode() + " 处理",
                    "修改 compat.nodb.mode 为 nodb / nodb-no-retain / db");
        }
        return CompatPreflightCheckItem.pass(itemName, "使用 " + mode.getMode());
    }

    // 升级基线配置体检：目录存在、含 jar、与当前包不同、组织前缀配置
    private CompatPreflightCheckItem checkBaselineConfig() {
        String itemName = "升级基线配置";
        String baselineDir = configureWrapper.getMainConfig(ConfigCompatKeyEnum.CKE_COMPAT_BASELINE_DIR);
        if (StringUtils.isBlank(baselineDir)) {
            return CompatPreflightCheckItem.pass(itemName, "未启用 compat.baseline.dir");
        }
        File baselineRoot = new File(baselineDir.trim());
        if (!baselineRoot.exists()) {
            return CompatPreflightCheckItem.warn(itemName, CompatPreflightCode.PREFLIGHT_BASELINE,
                    "compat.baseline.dir 不存在: " + baselineRoot.getAbsolutePath(),
                    "检查路径或先通过 oldPackagePath 自动解压");
        }
        if (!containsJar(baselineRoot)) {
            return CompatPreflightCheckItem.warn(itemName, CompatPreflightCode.PREFLIGHT_BASELINE,
                    "compat.baseline.dir 下未找到 jar: " + baselineRoot.getAbsolutePath(),
                    "确认旧包路径/解压层级，或检查 compat.package.jar.relative.paths 配置");
        }
        List<String> jarDirs = javaCG2ConfigureWrapper.getOtherConfigList(JavaCG2OtherConfigFileUseListEnum.OCFULE_JAR_DIR);
        if (jarDirs != null) {
            for (String jarDir : jarDirs) {
                if (StringUtils.isNotBlank(jarDir) && new File(jarDir.trim()).getAbsolutePath().equals(baselineRoot.getAbsolutePath())) {
                    return CompatPreflightCheckItem.warn(itemName, CompatPreflightCode.PREFLIGHT_BASELINE,
                            "compat.baseline.dir 与当前检查包路径相同: " + baselineRoot.getAbsolutePath(),
                            "基线应指向升级前包，当前包由 jar_dir 指定");
                }
            }
        }
        List<String> organizationPrefixes = configureWrapper.getOtherConfigList(
                OtherConfigFileUseListEnum.OCFULE_COMPATIBILITY_ORGANIZATION_PACKAGE_PREFIX);
        if (organizationPrefixes == null || organizationPrefixes.isEmpty()) {
            return CompatPreflightCheckItem.warn(itemName, CompatPreflightCode.PREFLIGHT_BASELINE,
                    "未配置 organization_package_prefixes.properties，组织内部包不会受基线降级保护",
                    "按需配置组织内部包前缀（每行一个）");
        }
        return CompatPreflightCheckItem.pass(itemName, "旧包目录可用，组织内部前缀已配置");
    }

    private boolean containsJar(File file) {
        if (file == null || !file.exists()) {
            return false;
        }
        if (file.isFile()) {
            return file.getName().endsWith(".jar") && !file.getName().contains("javacg2_merged");
        }
        File[] children = file.listFiles();
        if (children == null) {
            return false;
        }
        for (File child : children) {
            if (containsJar(child)) {
                return true;
            }
        }
        return false;
    }

    // 工具能力类探测
    private CompatPreflightCheckItem checkCapabilityClasses() {
        String itemName = "工具能力类探测";
        List<String> missingClassList = new ArrayList<>();
        for (String className : CAPABILITY_CLASS_NAMES) {
            try {
                Class.forName(className);
            } catch (ClassNotFoundException e) {
                missingClassList.add(className);
            }
        }
        if (!missingClassList.isEmpty()) {
            return CompatPreflightCheckItem.fail(itemName, CompatPreflightCode.PREFLIGHT_CAPABILITY,
                    "当前工具包缺少兼容性分析所需的类: " + StringUtils.join(missingClassList, " "),
                    "使用最新的 run_jacg.jar（gradlew gen_run_jar 重新生成）");
        }
        return CompatPreflightCheckItem.pass(itemName, "能力类齐全（含分析包生成器 " + CompatAnalysisPackGenerator.class.getSimpleName() + "）");
    }
}
