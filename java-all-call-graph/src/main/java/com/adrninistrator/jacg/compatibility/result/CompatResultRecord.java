package com.adrninistrator.jacg.compatibility.result;

/**
 * @author adrninistrator
 * @date 2026/8/16
 * @description: 兼容性检查结果记录（类级，对应结果文件中的一行），列定义见 RunnerJarCompatibilityCheckFast.FILE_HEADER_ARRAY
 */
public class CompatResultRecord {

    // 列数（与 RunnerJarCompatibilityCheckFast.FILE_HEADER_ARRAY 一致）
    public static final int COLUMN_NUM = 8;

    // 引用类名
    private final String erClassName;

    // 引用类（及对应外部类）上的@ConditionalOnClass注解属性
    private final String conditionalOnClassValue;

    // 引用类在jar文件中的路径
    private final String erClassPathInJar;

    // 引用类所在jar文件路径
    private final String erJarFullPath;

    // 引用类所在jar文件内部路径
    private final String erInnerJarPath;

    // 被引用的类名（缺失类）
    private final String eeClassName;

    // 项目类依赖链（最顶层项目类>…>直接引用方>被引用的类）
    private final String chain;

    // 优先级
    private final String priority;

    public CompatResultRecord(String erClassName, String conditionalOnClassValue, String erClassPathInJar, String erJarFullPath,
                              String erInnerJarPath, String eeClassName, String chain, String priority) {
        this.erClassName = erClassName;
        this.conditionalOnClassValue = conditionalOnClassValue;
        this.erClassPathInJar = erClassPathInJar;
        this.erJarFullPath = erJarFullPath;
        this.erInnerJarPath = erInnerJarPath;
        this.eeClassName = eeClassName;
        this.chain = chain;
        this.priority = priority;
    }

    /**
     * 判断依赖链中是否经过指定类（按链节点匹配，含被引用的缺失类）
     *
     * @param className 类名
     * @return true: 链中包含该类节点，或被引用类即为该类
     */
    public boolean isChainThroughClass(String className) {
        if (className == null || className.isEmpty()) {
            return false;
        }
        if (className.equals(eeClassName)) {
            return true;
        }
        if (chain == null || chain.isEmpty()) {
            return false;
        }
        for (String node : chain.split(">")) {
            if (className.equals(node)) {
                return true;
            }
        }
        return false;
    }

    public String getErClassName() {
        return erClassName;
    }

    public String getConditionalOnClassValue() {
        return conditionalOnClassValue;
    }

    public String getErClassPathInJar() {
        return erClassPathInJar;
    }

    public String getErJarFullPath() {
        return erJarFullPath;
    }

    public String getErInnerJarPath() {
        return erInnerJarPath;
    }

    public String getEeClassName() {
        return eeClassName;
    }

    public String getChain() {
        return chain;
    }

    public String getPriority() {
        return priority;
    }
}
