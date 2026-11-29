package com.adrninistrator.jacg.dto.compatibility;

/**
 * 旧包方法签名（类名 + 方法名(参数) + 返回类型）
 * <p>
 * 用于合并 CompatibilityBaselineIndex 继承查找方法的重复参数。
 *
 * @author adrninistrator
 * @date 2026/11/16
 */
public class MethodSignature {

    private final String className;
    private final String methodWithArgs;
    private final String returnType;

    public MethodSignature(String className, String methodWithArgs, String returnType) {
        this.className = className;
        this.methodWithArgs = methodWithArgs;
        this.returnType = returnType;
    }

    public String getClassName() {
        return className;
    }

    public String getMethodWithArgs() {
        return methodWithArgs;
    }

    public String getReturnType() {
        return returnType;
    }
}