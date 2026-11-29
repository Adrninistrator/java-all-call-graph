package com.adrninistrator.jacg.compatibility.archive;

import org.apache.commons.lang3.StringUtils;

import java.io.File;
import java.util.ArrayList;
import java.util.List;

/**
 * 发布包 jar 路径解析（2026-11-15）
 * <p>
 * 发布包的目录结构不是通用的（apps/lib 只是其中一种），因此不在代码中写死任何目录名：
 * - 通过 compat.package.jar.relative.paths 配置相对路径（逗号分隔，如 apps,lib,BOOT-INF/lib）；
 * - 未配置或配置的路径均不存在时，回退到发布包根目录（javacg2 递归扫描 jar）。
 *
 * @author adrninistrator
 * @since 4.1.2.2
 */
public final class CompatPackagePathResolver {

    private CompatPackagePathResolver() {
    }

    /**
     * 解析发布包中实际使用的 jar 路径
     *
     * @param packageRoot   发布包根目录
     * @param relativePaths 配置的相对路径列表（可为空）
     * @return 绝对路径列表；packageRoot 无效时返回空列表
     */
    public static List<String> resolve(File packageRoot, List<String> relativePaths) {
        List<String> result = new ArrayList<>();
        if (packageRoot == null || !packageRoot.exists()) {
            return result;
        }
        if (relativePaths != null) {
            for (String relativePath : relativePaths) {
                if (StringUtils.isBlank(relativePath)) {
                    continue;
                }
                File target = new File(packageRoot, relativePath.trim());
                if (target.exists()) {
                    result.add(target.getAbsolutePath());
                }
            }
        }
        if (result.isEmpty()) {
            result.add(packageRoot.getAbsolutePath());
        }
        return result;
    }

    /**
     * 解析发布包中实际存在的 jar 子目录及 jar 数（供解压结果/预检提示使用）
     * <p>
     * 不写死 apps/lib：优先使用 relativePaths；未配置时先看根目录自身，再扫描一层子目录。
     */
    public static List<JarDirInfo> resolveJarDirs(File packageRoot, List<String> relativePaths) {
        List<JarDirInfo> result = new ArrayList<>();
        if (packageRoot == null || !packageRoot.isDirectory()) {
            return result;
        }
        List<File> candidates = new ArrayList<>();
        if (relativePaths != null) {
            for (String relativePath : relativePaths) {
                if (StringUtils.isBlank(relativePath)) {
                    continue;
                }
                File target = new File(packageRoot, relativePath.trim());
                if (target.isDirectory()) {
                    candidates.add(target);
                }
            }
        }
        if (candidates.isEmpty()) {
            // 根目录直接含 jar 时使用根目录；否则使用含 jar 的一级子目录（如 apps/lib）
            if (countDirectJarFiles(packageRoot) > 0) {
                candidates.add(packageRoot);
            } else {
                File[] children = packageRoot.listFiles(File::isDirectory);
                if (children != null) {
                    for (File child : children) {
                        if (countJarFiles(child) > 0) {
                            candidates.add(child);
                        }
                    }
                }
            }
        }
        for (File candidate : candidates) {
            result.add(new JarDirInfo(candidate.getAbsolutePath(), countJarFiles(candidate)));
        }
        return result;
    }

    public static boolean isJarLikeFile(File file) {
        if (file == null || !file.isFile()) {
            return false;
        }
        String lowerName = file.getName().toLowerCase();
        return (lowerName.endsWith(".jar") || lowerName.endsWith(".war") || lowerName.endsWith(".jmod"))
                && !file.getName().contains("javacg2_merged");
    }

    private static int countDirectJarFiles(File dir) {
        if (dir == null || !dir.isDirectory()) {
            return 0;
        }
        File[] jarFiles = dir.listFiles(File::isFile);
        if (jarFiles == null) {
            return 0;
        }
        int count = 0;
        for (File jarFile : jarFiles) {
            if (isJarLikeFile(jarFile)) {
                count++;
            }
        }
        return count;
    }

    private static int countJarFiles(File file) {
        if (file == null || !file.exists()) {
            return 0;
        }
        if (file.isFile()) {
            return isJarLikeFile(file) ? 1 : 0;
        }
        File[] children = file.listFiles();
        if (children == null) {
            return 0;
        }
        int count = 0;
        for (File child : children) {
            count += countJarFiles(child);
        }
        return count;
    }

    /**
     * 解析配置值：逗号/分号/换行分隔
     */
    public static List<String> parseRelativePaths(String value) {
        List<String> result = new ArrayList<>();
        if (StringUtils.isBlank(value)) {
            return result;
        }
        for (String item : value.split("[,;\\n\\r]")) {
            if (StringUtils.isNotBlank(item)) {
                result.add(item.trim());
            }
        }
        return result;
    }
}