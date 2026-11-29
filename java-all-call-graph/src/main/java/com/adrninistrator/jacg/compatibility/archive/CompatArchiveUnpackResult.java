package com.adrninistrator.jacg.compatibility.archive;

/**
 * 兼容性检查输入压缩包解压结果
 *
 * @author adrninistrator
 * @since 4.1.2.3
 */
public class CompatArchiveUnpackResult {

    // 解压目录（绝对路径）
    private final String unpackDir;

    // 实际解压出的文件数
    private final int fileNum;

    // 实际解压出的总字节数
    private final long totalBytes;

    // 因安全限制被跳过的条目数（绝对路径、..、符号链接等）
    private final int skippedNum;

    public CompatArchiveUnpackResult(String unpackDir, int fileNum, long totalBytes, int skippedNum) {
        this.unpackDir = unpackDir;
        this.fileNum = fileNum;
        this.totalBytes = totalBytes;
        this.skippedNum = skippedNum;
    }

    public String getUnpackDir() {
        return unpackDir;
    }

    public int getFileNum() {
        return fileNum;
    }

    public long getTotalBytes() {
        return totalBytes;
    }

    public long getSizeMb() {
        return totalBytes / 1024 / 1024;
    }

    public int getSkippedNum() {
        return skippedNum;
    }
}