package com.adrninistrator.jacg.conf;

import org.apache.commons.io.IOUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.File;
import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.StandardOpenOption;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Set;

/**
 * 项目/配置目录缺失配置键自动补齐（2026-10-18）
 * <p>
 * 背景：本组件与 java-callgraph2 新版本会新增配置参数，其中部分参数（如 {@code db.h2.compact}）要求在配置文件中
 * 显式指定；使用旧版本生成的配置目录（目录中的配置文件由旧版本模板写入）缺少新增键，新版本运行时会报
 * "需要使用的配置参数未在配置文件中指定" 导致功能不可用——本组件与 java-callgraph2 的 CLI 用户升级后同样会遇到。
 * <p>
 * 处理方式：以 classpath 中组件自带的标准配置模板为参照，将目录中缺失的键（连同其注释块）以模板默认值追加到
 * 配置文件末尾。只追加缺失键，不修改已存在的键（用户对已有参数的修改全部保留）。幂等，可重复执行。
 *
 * @author adrninistrator
 * @since 4.1.2.3
 */
public final class JACGConfigBackfill {

    private static final Logger logger = LoggerFactory.getLogger(JACGConfigBackfill.class);

    /*
        需要检查补齐的配置文件（相对目录路径，与classpath中的模板资源路径一致）
        - _jacg_config/config.properties：本组件主配置（ConfigKeyEnum）
        - _jacg_config/config_db.properties：本组件数据库配置（ConfigDbKeyEnum，db.h2.compact等要求显式存在）
        - _jacg_config/compat.properties：本组件兼容性检查配置（ConfigCompatKeyEnum，2026-11-06 拆分）
        - _javacg2_config/config.properties：java-callgraph2主配置（JavaCG2ConfigKeyEnum，模板位于java-callgraph2组件内）
        其余配置文件（jar_dir等List/Set/EL配置）为项目数据文件、非模板默认值，不补齐
     */
    private static final String[] CONFIG_FILE_PATHS = {
            "_jacg_config/config.properties",
            "_jacg_config/config_db.properties",
            "_jacg_config/compat.properties",
            "_javacg2_config/config.properties"
    };

    /*
        文件不存在时直接按模板创建（旧配置目录可能没有新增的配置文件；
        不创建会导致读取配置参数时报"读取配置文件出错"）
     */
    private static final String[] CREATE_IF_MISSING_FILE_PATHS = {
            "_jacg_config/compat.properties",
            // 兼容性检查 EL/列表配置文件在旧项目目录中可能不存在
            "_jacg_jar_compatibility/project_class_scope.av",
            "_jacg_jar_compatibility/skip_compiled_project_scope.av",
            "_jacg_jar_compatibility/compatibility_check_entry_class.av",
            "_jacg_jar_compatibility/compatibility_check_focus_class_reference.av",
            "_jacg_jar_compatibility/compatibility_check_ignore_class_reference.av",
            "_jacg_jar_compatibility/organization_package_prefixes.properties",
            "_jacg_jar_compatibility/other_h2_db_path.properties"
    };

    private static final String BACKFILL_HEADER = "# 以下配置参数由服务自动补齐（库版本升级新增参数，使用默认值，可按需修改）";

    private JACGConfigBackfill() {
    }

    /**
     * 对一个配置目录补齐缺失的配置键（目录中配置文件不存在时跳过该文件）
     *
     * @param dir 配置目录路径（形如conf目录或项目目录，其下含_jacg_config等子目录）
     * @return 补齐的键数量
     */
    public static int backfillDir(String dir) {
        if (dir == null || dir.trim().isEmpty()) {
            return 0;
        }
        int total = 0;
        for (String relativePath : CREATE_IF_MISSING_FILE_PATHS) {
            total += createIfMissing(dir, relativePath);
        }
        for (String relativePath : CONFIG_FILE_PATHS) {
            total += backfillOneFile(dir, relativePath);
        }
        return total;
    }

    /**
     * 配置文件不存在时按 classpath 模板直接创建
     *
     * @param dir          目录路径
     * @param relativePath 配置文件相对路径
     * @return 创建的配置项数量（0代表文件已存在或模板不存在）
     */
    private static int createIfMissing(String dir, String relativePath) {
        File targetFile = new File(dir, relativePath);
        if (targetFile.isFile()) {
            return 0;
        }
        List<String> templateLines = readTemplateLines(relativePath);
        if (templateLines == null || templateLines.isEmpty()) {
            logger.warn("配置模板不存在，无法创建配置文件: {}", relativePath);
            return 0;
        }
        File parentDir = targetFile.getParentFile();
        if (parentDir != null && !parentDir.isDirectory() && !parentDir.mkdirs()) {
            logger.warn("创建配置目录失败: {}", parentDir.getAbsolutePath());
            return 0;
        }
        try {
            Files.write(targetFile.toPath(), String.join(System.lineSeparator(), templateLines).getBytes(StandardCharsets.UTF_8));
            logger.info("配置文件不存在，已按模板创建: {}", targetFile.getAbsolutePath());
            return templateLines.size();
        } catch (IOException e) {
            logger.warn("创建配置文件失败: {}", targetFile.getAbsolutePath(), e);
            return 0;
        }
    }

    /**
     * 补齐单个配置文件中缺失的键
     *
     * @param dir          目录路径
     * @param relativePath 配置文件相对路径
     * @return 补齐的键数量（0代表无需补齐或文件/模板不存在）
     */
    private static int backfillOneFile(String dir, String relativePath) {
        File targetFile = new File(dir, relativePath);
        if (!targetFile.isFile()) {
            // 配置文件不存在属于其他问题（使用方负责生成），不处理
            return 0;
        }

        List<String> templateLines = readTemplateLines(relativePath);
        if (templateLines == null || templateLines.isEmpty()) {
            return 0;
        }

        List<String> existingLines;
        try {
            existingLines = Files.readAllLines(targetFile.toPath(), StandardCharsets.UTF_8);
        } catch (IOException e) {
            logger.warn("读取配置文件失败，跳过补齐: {}", targetFile.getAbsolutePath(), e);
            return 0;
        }

        Set<String> existingKeys = parseKeys(existingLines);
        List<String> appendLines = new ArrayList<>();
        for (String templateLine : templateLines) {
            String key = parseKey(templateLine);
            if (key == null || existingKeys.contains(key)) {
                continue;
            }
            // 缺失的键：连同其前置注释块一起追加（保持模板中的说明可用）
            appendLines.addAll(collectCommentBlockBefore(templateLines, templateLine));
            appendLines.add(templateLine);
        }

        if (appendLines.isEmpty()) {
            return 0;
        }

        try {
            appendLines.add(0, "");
            appendLines.add(1, BACKFILL_HEADER);
            appendLines.add("");
            Files.write(targetFile.toPath(), String.join(System.lineSeparator(), appendLines).getBytes(StandardCharsets.UTF_8),
                    StandardOpenOption.CREATE, StandardOpenOption.APPEND);
        } catch (IOException e) {
            logger.warn("写入配置文件补齐内容失败: {}", targetFile.getAbsolutePath(), e);
            return 0;
        }
        logger.info("补齐配置文件缺失参数: file={}, 追加键数={}", relativePath, countKeyLines(appendLines));
        return countKeyLines(appendLines);
    }

    // 读取classpath中的配置模板（null代表资源不存在）
    private static List<String> readTemplateLines(String relativePath) {
        try (InputStream inputStream = JACGConfigBackfill.class.getClassLoader().getResourceAsStream(relativePath)) {
            if (inputStream == null) {
                return null;
            }
            String templateText = IOUtils.toString(inputStream, StandardCharsets.UTF_8);
            String[] lines = templateText.split("\\R", -1);
            List<String> lineList = new ArrayList<>(lines.length);
            for (String line : lines) {
                lineList.add(line);
            }
            return lineList;
        } catch (IOException e) {
            logger.warn("读取配置模板失败: {}", relativePath, e);
            return null;
        }
    }

    // 解析配置文件中全部键名
    private static Set<String> parseKeys(List<String> lines) {
        Set<String> keys = new HashSet<>();
        for (String line : lines) {
            String key = parseKey(line);
            if (key != null) {
                keys.add(key);
            }
        }
        return keys;
    }

    // 解析单行的键名（非键行返回null：注释、空行、无=的行）
    private static String parseKey(String line) {
        String trimmed = line.trim();
        if (trimmed.isEmpty() || trimmed.startsWith("#") || trimmed.startsWith("!")) {
            return null;
        }
        int eqIndex = trimmed.indexOf('=');
        if (eqIndex <= 0) {
            return null;
        }
        return trimmed.substring(0, eqIndex).trim();
    }

    // 收集模板中指定键行之前紧邻的注释块（遇到空行或上一个键行截止）
    private static List<String> collectCommentBlockBefore(List<String> templateLines, String keyLine) {
        List<String> comments = new ArrayList<>();
        int index = templateLines.indexOf(keyLine);
        for (int i = index - 1; i >= 0; i--) {
            String line = templateLines.get(i);
            String trimmed = line.trim();
            if (trimmed.isEmpty() || parseKey(line) != null) {
                break;
            }
            if (trimmed.startsWith("#") || trimmed.startsWith("!")) {
                comments.add(0, line);
                continue;
            }
            break;
        }
        return comments;
    }

    private static int countKeyLines(List<String> lines) {
        int count = 0;
        for (String line : lines) {
            if (parseKey(line) != null) {
                count++;
            }
        }
        return count;
    }
}
