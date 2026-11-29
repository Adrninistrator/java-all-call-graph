package com.adrninistrator.jacg.compatibility.archive;

import com.adrninistrator.javacg2.exceptions.JavaCG2RuntimeException;
import org.apache.commons.compress.archivers.tar.TarArchiveEntry;
import org.apache.commons.compress.archivers.tar.TarArchiveInputStream;
import org.apache.commons.compress.archivers.zip.ZipArchiveEntry;
import org.apache.commons.compress.archivers.zip.ZipArchiveInputStream;
import org.apache.commons.compress.compressors.gzip.GzipCompressorInputStream;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.BufferedInputStream;
import java.io.File;
import java.io.FileInputStream;
import java.io.FileOutputStream;
import java.io.InputStream;
import java.io.OutputStream;
import java.util.Locale;

/**
 * 兼容性检查输入压缩包解压（支持 .tar.gz / .tgz / .zip）
 *
 * <p>安全约束：
 * <ul>
 *   <li>拒绝绝对路径、包含 {@code ..} 的条目、符号链接/硬链接；</li>
 *   <li>解压后的 canonical 路径必须位于目标目录内；</li>
 *   <li>限制条目数、单文件大小、总解压大小（防 zip bomb）；</li>
 *   <li>目标目录必须不存在或为空，避免覆盖。</li>
 * </ul>
 *
 * <p>适用场景：jacg/javacg2 的解析入口只接受 jar/war/jmod/目录/class，
 * 收到 .tar.gz 时需要先解压再作为输入。
 *
 * @author adrninistrator
 * @since 4.1.2.3
 */
public final class CompatArchiveUnpacker {

    private static final Logger logger = LoggerFactory.getLogger(CompatArchiveUnpacker.class);

    // 最大条目数
    public static final int MAX_ENTRIES = 200_000;
    // 单文件最大字节数（4GB）
    public static final long MAX_FILE_BYTES = 4L * 1024 * 1024 * 1024;
    // 总解压最大字节数（20GB）
    public static final long MAX_TOTAL_BYTES = 20L * 1024 * 1024 * 1024;
    // 探测 jar 文件时的最大目录深度
    
    private CompatArchiveUnpacker() {
    }

    /**
     * 解压压缩包到目标目录，并探测建议的 jar 输入路径
     *
     * @param archive 压缩包文件（.tar.gz / .tgz / .zip）
     * @param dstDir  目标目录（必须不存在或为空）
     * @return 解压结果
     * @throws Exception 解压失败或违反安全限制
     */
    public static CompatArchiveUnpackResult unpack(File archive, File dstDir) throws Exception {
        if (archive == null || !archive.isFile()) {
            throw new JavaCG2RuntimeException("压缩包不存在: " + archive);
        }
        String lowerName = archive.getName().toLowerCase(Locale.ROOT);
        boolean zip = lowerName.endsWith(".zip");
        boolean tarGz = lowerName.endsWith(".tar.gz") || lowerName.endsWith(".tgz");
        boolean plainTar = lowerName.endsWith(".tar");
        if (!zip && !tarGz && !plainTar) {
            throw new JavaCG2RuntimeException("仅支持 .tar / .tar.gz / .tgz / .zip: " + archive.getName());
        }

        if (dstDir.exists()) {
            File[] existing = dstDir.listFiles();
            if (existing != null && existing.length > 0) {
                throw new JavaCG2RuntimeException("解压目录非空，拒绝覆盖: " + dstDir.getAbsolutePath());
            }
        } else if (!dstDir.mkdirs() && !dstDir.isDirectory()) {
            throw new JavaCG2RuntimeException("创建解压目录失败: " + dstDir.getAbsolutePath());
        }

        String dstCanonical = dstDir.getCanonicalPath();
        int[] counter = new int[]{0, 0};
        long[] totalBytes = new long[]{0L};

        try (InputStream fileIn = new BufferedInputStream(new FileInputStream(archive))) {
            if (zip) {
                try (ZipArchiveInputStream zipIn = new ZipArchiveInputStream(fileIn)) {
                    ZipArchiveEntry entry;
                    while ((entry = zipIn.getNextZipEntry()) != null) {
                        if (entry.isDirectory()) {
                            continue;
                        }
                        unpackOne(zipIn, entry.getName(), dstDir, dstCanonical, counter, totalBytes, null);
                    }
                }
            } else if (plainTar) {
                try (TarArchiveInputStream tarIn = new TarArchiveInputStream(fileIn)) {
                    TarArchiveEntry entry;
                    while ((entry = tarIn.getNextTarEntry()) != null) {
                        if (entry.isDirectory()) {
                            continue;
                        }
                        unpackOne(tarIn, entry.getName(), dstDir, dstCanonical, counter, totalBytes, entry);
                    }
                }
            } else {
                try (GzipCompressorInputStream gzipIn = new GzipCompressorInputStream(fileIn);
                     TarArchiveInputStream tarIn = new TarArchiveInputStream(gzipIn)) {
                    TarArchiveEntry entry;
                    while ((entry = tarIn.getNextTarEntry()) != null) {
                        if (entry.isDirectory()) {
                            continue;
                        }
                        unpackOne(tarIn, entry.getName(), dstDir, dstCanonical, counter, totalBytes, entry);
                    }
                }
            }
        }

        logger.info("压缩包解压完成: archive={}, dst={}, files={}, size={}MB, skipped={}",
                archive.getAbsolutePath(), dstCanonical, counter[0], totalBytes[0] / 1024 / 1024, counter[1]);
        return new CompatArchiveUnpackResult(dstCanonical, counter[0], totalBytes[0], counter[1]);
    }

    private static void unpackOne(InputStream in, String entryName, File dstDir, String dstCanonical,
                                  int[] counter, long[] totalBytes, TarArchiveEntry tarEntry) throws Exception {
        if (tarEntry != null && (tarEntry.isSymbolicLink() || tarEntry.isLink())) {
            counter[1]++;
            logger.warn("跳过符号链接/硬链接条目: {}", entryName);
            return;
        }
        String normalized = entryName == null ? "" : entryName.replace('\\', '/');
        if (!isSafeEntryName(normalized)) {
            counter[1]++;
            logger.warn("跳过不安全条目（绝对路径或包含..）: {}", entryName);
            return;
        }
        File target = new File(dstDir, normalized);
        String targetCanonical = target.getCanonicalPath();
        if (!targetCanonical.equals(dstCanonical) && !targetCanonical.startsWith(dstCanonical + File.separator)) {
            counter[1]++;
            logger.warn("跳过越界条目: {}", entryName);
            return;
        }
        File parent = target.getParentFile();
        if (parent != null && !parent.isDirectory() && !parent.mkdirs()) {
            throw new JavaCG2RuntimeException("创建目录失败: " + parent.getAbsolutePath());
        }

        long entryBytes = 0L;
        try (OutputStream out = new FileOutputStream(target)) {
            byte[] buffer = new byte[8192];
            int len;
            while ((len = in.read(buffer)) > 0) {
                entryBytes += len;
                totalBytes[0] += len;
                if (entryBytes > MAX_FILE_BYTES) {
                    throw new JavaCG2RuntimeException("单个文件超过限制 " + MAX_FILE_BYTES + " 字节: " + normalized);
                }
                if (totalBytes[0] > MAX_TOTAL_BYTES) {
                    throw new JavaCG2RuntimeException("解压总大小超过限制 " + MAX_TOTAL_BYTES + " 字节");
                }
                out.write(buffer, 0, len);
            }
        }
        counter[0]++;
        if (counter[0] > MAX_ENTRIES) {
            throw new JavaCG2RuntimeException("解压条目数超过限制 " + MAX_ENTRIES);
        }
    }

    private static boolean isSafeEntryName(String name) {
        if (name.isEmpty() || name.startsWith("/") || name.matches("^[A-Za-z]:.*")) {
            return false;
        }
        for (String part : name.split("/")) {
            if ("..".equals(part)) {
                return false;
            }
        }
        return true;
    }

    }