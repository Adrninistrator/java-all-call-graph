package com.adrninistrator.jacg.dto.compatibility;

/**
 * @author adrninistrator
 * @date 2026/8/8
 * @description: 类的提供方信息（哪个jar提供了指定类），用于类提供方反查
 */
public class ClassProviderInfo {

    private String className;

    private String jarFullPath;

    private String innerJarPath;

    public String getClassName() {
        return className;
    }

    public void setClassName(String className) {
        this.className = className;
    }

    public String getJarFullPath() {
        return jarFullPath;
    }

    public void setJarFullPath(String jarFullPath) {
        this.jarFullPath = jarFullPath;
    }

    public String getInnerJarPath() {
        return innerJarPath;
    }

    public void setInnerJarPath(String innerJarPath) {
        this.innerJarPath = innerJarPath;
    }
}
