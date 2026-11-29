package com.adrninistrator.jacg.compatibility;

import org.apache.commons.io.FileUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.File;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.List;
import java.util.regex.Pattern;

/**
 * 兼容性检查结果目录清理
 * <p>
 * 每次兼容性检查都会在 _jacg_o_jcc 下生成一个 _时间戳 结果目录（含 Markdown/Excel 等大文件），
 * 长期使用会占用较多磁盘；按修改时间只保留最近的若干个目录。
 *
 * @author adrninistrator
 * @date 2026/11/9
 */
public class CompatibilityOutputDirUtil {

    private static final Logger logger = LoggerFactory.getLogger(CompatibilityOutputDirUtil.class);

    // 默认保留的结果目录数量（含本次生成）
    public static final int DEFAULT_KEEP_NUM = 5;

    // 兼容性检查默认生成的结果目录名称（app.name 与 output.dir.flag 均为空时）：_20261109-200618.602
    private static final Pattern RESULT_DIR_NAME_PATTERN = Pattern.compile("^_\\d{8}-\\d{6}\\.\\d{3}$");

    private CompatibilityOutputDirUtil() {
    }

    /**
     * 清理历史结果目录
     *
     * @param resultRootDirPath     结果根目录（_jacg_o_jcc）
     * @param keepNum               保留数量（含本次生成），小于1时按1处理
     * @param currentResultDirPath  本次生成的结果目录，始终保留，可为null
     */
    public static void cleanupOldResultDirs(String resultRootDirPath, int keepNum, String currentResultDirPath) {
        if (resultRootDirPath == null) {
            return;
        }
        File resultRootDir = new File(resultRootDirPath);
        if (!resultRootDir.isDirectory()) {
            return;
        }
        if (keepNum < 1) {
            keepNum = 1;
        }
        File[] dirs = resultRootDir.listFiles(file -> file.isDirectory() && RESULT_DIR_NAME_PATTERN.matcher(file.getName()).matches());
        if (dirs == null || dirs.length <= keepNum) {
            return;
        }
        List<File> dirList = new ArrayList<>(Arrays.asList(dirs));
        // 按修改时间倒序，最新的在前
        dirList.sort(Comparator.comparingLong(File::lastModified).reversed());

        int deletedNum = 0;
        long freedBytes = 0;
        for (int i = 0; i < dirList.size(); i++) {
            File dir = dirList.get(i);
            // 保留最近的 keepNum 个，且本次生成的结果目录始终保留
            if (i < keepNum || dir.getAbsolutePath().equals(currentResultDirPath)) {
                continue;
            }
            long dirSize = FileUtils.sizeOfDirectory(dir);
            if (FileUtils.deleteQuietly(dir)) {
                deletedNum++;
                freedBytes += dirSize;
            } else {
                logger.warn("清理历史结果目录失败 {}", dir.getAbsolutePath());
            }
        }
        logger.info("清理历史结果目录完成，保留最近 {} 个，删除 {} 个，释放 {}MB", keepNum, deletedNum, freedBytes / 1024 / 1024);
    }
}