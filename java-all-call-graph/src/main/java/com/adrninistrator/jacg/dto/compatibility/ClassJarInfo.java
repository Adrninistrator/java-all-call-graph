package com.adrninistrator.jacg.dto.compatibility;

/**
 * @author adrninistrator
 * @date 2026/8/11
 * @description: 类的jar归属信息（类所在jar文件），用于兼容性分析中给依赖链节点标注jar归属、定位版本边界
 */
public class ClassJarInfo {

    // 完整类名
    private final String className;

    // 唯一类名（简单类名；重复同名类时为完整类名）
    private final String simpleClassName;

    // 类所在的jar文件序号
    private final int jarNum;

    // 类所在的jar文件完整路径
    private final String jarFullPath;

    // 类所在的jar文件名
    private final String jarFileName;

    // jar 类型（J/D/JIJ/FJ）
    private final String jarType;

    // 内嵌 jar 路径（仅 JIJ）
    private final String innerJarPath;

    // 类在 jar 中的路径
    private final String classPath;

    public ClassJarInfo(String className, String simpleClassName, int jarNum, String jarFullPath, String jarFileName) {
        this(className, simpleClassName, jarNum, jarFullPath, jarFileName, null, null, null);
    }

    public ClassJarInfo(String className, String simpleClassName, int jarNum, String jarFullPath, String jarFileName,
                        String jarType, String innerJarPath, String classPath) {
        this.className = className;
        this.simpleClassName = simpleClassName;
        this.jarNum = jarNum;
        this.jarFullPath = jarFullPath;
        this.jarFileName = jarFileName;
        this.jarType = jarType;
        this.innerJarPath = innerJarPath;
        this.classPath = classPath;
    }

    public String getClassName() {
        return className;
    }

    public String getSimpleClassName() {
        return simpleClassName;
    }

    public int getJarNum() {
        return jarNum;
    }

    public String getJarFullPath() {
        return jarFullPath;
    }

    public String getJarFileName() {
        return jarFileName;
    }

    public String getJarType() {
        return jarType;
    }

    public String getInnerJarPath() {
        return innerJarPath;
    }

    public String getClassPath() {
        return classPath;
    }
}
