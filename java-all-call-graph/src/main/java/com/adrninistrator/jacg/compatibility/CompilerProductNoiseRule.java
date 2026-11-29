package com.adrninistrator.jacg.compatibility;

import org.apache.commons.lang3.StringUtils;

/**
 * 兼容性检查的编译器产物噪音规则（纯判定函数，便于单元测试）
 * <p>
 * 识别四类由编译器/运行时生成的产物，避免其落入"未找到被调用方法/字段"的人工复核：
 * 1. 合成方法（ACC_SYNTHETIC 对应的 access$NNN 内部访问器、lambda$ 方法引用实现）
 * 2. 枚举合成方法（values/valueOf，编译器为枚举生成）
 * 3. 动态代理生成类（CGLIB/Spring 等，类名含 $$，运行时生成，静态解析天然不可见）
 * 4. 常量内联疑似（static final 编译期常量被调用方内联为字面量，字段运行时不存在也无影响）
 * <p>
 * 判定为"疑似"而非定论：规则命中只将记录降级到单独结果文件（b.3/c.3），不删除，保留人工核对能力。
 * 真实信号边界由调用方保证（如枚举合成方法仅在类仍为枚举时降级，类不再是枚举时保留原判定）。
 *
 * @author adrninistrator
 * @date 2026/10/17
 */
public final class CompilerProductNoiseRule {

    // 动态代理生成类命名标志（CGLIB/Spring 等代理生成类名中包含）
    private static final String PROXY_CLASS_NAME_FLAG = "$$";

    // 编译器合成方法名前缀（内部类访问器）
    private static final String SYNTHETIC_ACCESS_PREFIX = "access$";

    // 编译器合成方法名前缀（方法引用/lambda 实现）
    private static final String SYNTHETIC_LAMBDA_PREFIX = "lambda$";

    // 枚举合成方法名
    private static final String ENUM_SYNTHETIC_METHOD_VALUES = "values";
    private static final String ENUM_SYNTHETIC_METHOD_VALUE_OF = "valueOf";

    private CompilerProductNoiseRule() {
        throw new IllegalStateException("illegal");
    }

    /**
     * 方法名是否为编译器合成方法（access$NNN 内部访问器 / lambda$xxx 方法引用实现）
     * 项目代码不应对其有语义依赖，跨版本重编译后编号/形态变化导致查不到属预期
     *
     * @param methodName 方法名（不含参数）
     * @return true: 是
     */
    public static boolean isCompilerSyntheticMethodName(String methodName) {
        return methodName != null && (methodName.startsWith(SYNTHETIC_ACCESS_PREFIX) || methodName.startsWith(SYNTHETIC_LAMBDA_PREFIX));
    }

    /**
     * 方法名是否为枚举编译器合成方法（values/valueOf）
     * 调用方需先确认类存在且仍为枚举（类不再是枚举时为真实信号，不降级）
     *
     * @param methodName 方法名（不含参数）
     * @return true: 是
     */
    public static boolean isEnumSyntheticMethodName(String methodName) {
        return ENUM_SYNTHETIC_METHOD_VALUES.equals(methodName) || ENUM_SYNTHETIC_METHOD_VALUE_OF.equals(methodName);
    }

    /**
     * 类名是否为动态代理生成类（CGLIB/Spring 等，类名含 $$，运行时生成，静态解析库中天然不存在）
     *
     * @param className 完整类名
     * @return true: 是
     */
    public static boolean isProxyGeneratedClassName(String className) {
        return className != null && className.contains(PROXY_CLASS_NAME_FLAG);
    }

    /**
     * 字段是否疑似编译期常量内联（启发式，非定论）
     * 判定条件（全部满足）：
     * - 字段名全大写（常量命名约定，允许数字/下划线）
     * - 静态访问（使用记录的static_flag）
     * - 字段类型为基本类型或String（编译期内联的合法类型，其余类型不内联）
     * <p>
     * 背景：static final 基本类型/String 常量在调用方编译时被内联为字面量，运行时不依赖字段存在，
     * 目标库中该字段不存在时通常无运行时影响；因调用方编译时的字段属性不可考，仅能按命名与类型约定判疑似
     *
     * @param fieldName     字段名
     * @param fieldType     字段类型
     * @param staticAccess  使用记录中是否为静态访问
     * @return true: 疑似
     */
    public static boolean isConstantInlineSuspect(String fieldName, String fieldType, boolean staticAccess) {
        if (StringUtils.isBlank(fieldName) || StringUtils.isBlank(fieldType) || !staticAccess) {
            return false;
        }
        // 字段名全大写（允许数字与下划线）
        for (char c : fieldName.toCharArray()) {
            if (Character.isLowerCase(c)) {
                return false;
            }
        }
        // 字段类型为基本类型或String（编译期内联的合法类型）
        String rawType = StringUtils.substringBeforeLast(fieldType, "[]");
        return com.adrninistrator.javacg2.common.enums.JavaCG2ConstantTypeEnum.getFromType(rawType).isPrimitive()
                || String.class.getName().equals(rawType);
    }
}
