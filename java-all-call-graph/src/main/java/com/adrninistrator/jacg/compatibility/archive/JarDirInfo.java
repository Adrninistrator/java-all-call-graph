package com.adrninistrator.jacg.compatibility.archive;

/**
 * jar 子目录信息（路径 + jar 数）
 *
 * @author adrninistrator
 * @date 2026/11/17
 */
public class JarDirInfo {

    private final String path;
    private final int jarCount;

    public JarDirInfo(String path, int jarCount) {
        this.path = path;
        this.jarCount = jarCount;
    }

    public String getPath() {
        return path;
    }

    public int getJarCount() {
        return jarCount;
    }
}