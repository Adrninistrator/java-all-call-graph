package com.adrninistrator.jacg.el.enums;

import com.adrninistrator.jacg.common.enums.InputDirEnum;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.el.checker.ElChecker4JCCClassReference;
import com.adrninistrator.jacg.el.checker.ElChecker4JCCEntryClass;
import com.adrninistrator.jacg.el.checker.ElChecker4JCCFocusClassReference;
import com.adrninistrator.jacg.el.checker.ElChecker4JCCProjectClassScope;
import com.adrninistrator.jacg.el.checker.ElChecker4JCCSkipCompiledProjectScope;
import com.adrninistrator.jacg.el.checker.ElChecker4JarDiff;
import com.adrninistrator.jacg.el.checker.ElChecker4MethodCall;
import com.adrninistrator.jacg.el.checker.ElChecker4SpringAOP;
import com.adrninistrator.javacg2.common.JavaCG2Constants;
import com.adrninistrator.javacg2.el.checker.AbstractElChecker;
import com.adrninistrator.javacg2.el.enums.CommonElAllowedVariableEnum;
import com.adrninistrator.javacg2.el.enums.JavaCG2ElAllowedVariableEnum;
import com.adrninistrator.javacg2.el.enums.interfaces.ElAllowedVariableInterface;
import com.adrninistrator.javacg2.el.enums.interfaces.ElConfigInterface;

/**
 * @author adrninistrator
 * @date 2025/2/15
 * @description: 使用表达式语言的配置文件枚举
 */
public enum ElConfigEnum implements ElConfigInterface {
    ECE_EXAMPLE(InputDirEnum.IDE_EL_EXAMPLE.getDirName() + "/el_usage" + JavaCG2Constants.EXT_MD, new String[]{"表达式示例文件"}, null, null, false, ""),
    ECE_GEN_ALL_CALL_GRAPH_IGNORE_METHOD_CALL(InputDirEnum.IDE_GEN_ALL_CALL_GRAPH.getDirName() + "/gen_call_graph_ignore_method_call.av",
            new String[]{"指定生成方法完整调用链时是否跳过解析特定的方法调用，支持通过方法调用类型、调用方法或被调用方法等判断"},
            new ElAllowedVariableInterface[]{
                    CommonElAllowedVariableEnum.EAVE_METHOD_CALL_TYPE,
                    CommonElAllowedVariableEnum.EAVE_MC_ER_CLASS_NAME,
                    CommonElAllowedVariableEnum.EAVE_MC_ER_PACKAGE_NAME,
                    CommonElAllowedVariableEnum.EAVE_MC_ER_SIMPLE_CLASS_NAME,
                    CommonElAllowedVariableEnum.EAVE_MC_ER_METHOD_NAME,
                    CommonElAllowedVariableEnum.EAVE_MC_ER_METHOD_ARG_NUM,
                    CommonElAllowedVariableEnum.EAVE_MC_ER_FULL_METHOD,
                    CommonElAllowedVariableEnum.EAVE_MC_EE_CLASS_NAME,
                    CommonElAllowedVariableEnum.EAVE_MC_EE_PACKAGE_NAME,
                    CommonElAllowedVariableEnum.EAVE_MC_EE_SIMPLE_CLASS_NAME,
                    CommonElAllowedVariableEnum.EAVE_MC_EE_METHOD_NAME,
                    CommonElAllowedVariableEnum.EAVE_MC_EE_METHOD_ARG_NUM,
                    CommonElAllowedVariableEnum.EAVE_MC_EE_FULL_METHOD,
                    ElAllowedVariableEnum.EAVE_MC_FLAGS_ENUM
            }, ElChecker4MethodCall.class, true, ""),
    ECE_SPRING_AOP_IGNORE_SPRING_BEAN_CLASS(InputDirEnum.IDE_SPRING_AOP.getDirName() + "/spring_aop_ignore_spring_bean_class.av",
            new String[]{"指定解析Spring AOP影响方法时忽略哪些Spring Bean类，支持指定类名、包名、简单类名"},
            new ElAllowedVariableInterface[]{
                    JavaCG2ElAllowedVariableEnum.EAVE_PARSE_CLASS_NAME,
                    JavaCG2ElAllowedVariableEnum.EAVE_PARSE_PACKAGE_NAME,
                    JavaCG2ElAllowedVariableEnum.EAVE_PARSE_SIMPLE_CLASS_NAME,
            }, ElChecker4SpringAOP.class, true, ""),
    ECE_JAR_DIFF_GEN_ALL_CALL_GRAPH_IGNORE_CALLEE(InputDirEnum.IDE_JAR_DIFF.getDirName() + "/jar_diff_gen_all_call_graph_ignore_callee.av",
            new String[]{"JarDiff获得发生变化的方法的影响范围时（生成向上的方法完整调用链及调用堆栈），指定发生变化的方法中，需要忽略的方法"},
            new ElAllowedVariableInterface[]{
                    JavaCG2ElAllowedVariableEnum.EAVE_PARSE_CLASS_NAME,
                    JavaCG2ElAllowedVariableEnum.EAVE_PARSE_PACKAGE_NAME,
                    JavaCG2ElAllowedVariableEnum.EAVE_PARSE_SIMPLE_CLASS_NAME,
                    JavaCG2ElAllowedVariableEnum.EAVE_PARSE_METHOD_NAME,
                    JavaCG2ElAllowedVariableEnum.EAVE_PARSE_METHOD_ARG_NUM,
                    JavaCG2ElAllowedVariableEnum.EAVE_PARSE_FULL_METHOD,
            }, ElChecker4JarDiff.class, true, ""),
    ECE_JAR_DIFF_GEN_ALL_CALL_GRAPH_IGNORE_CALLER(InputDirEnum.IDE_JAR_DIFF.getDirName() + "/jar_diff_gen_all_call_graph_ignore_caller.av",
            new String[]{"JarDiff获得发生变化的方法向下的方法完整调用链时，指定发生变化的方法中，需要忽略的方法"},
            new ElAllowedVariableInterface[]{
                    JavaCG2ElAllowedVariableEnum.EAVE_PARSE_CLASS_NAME,
                    JavaCG2ElAllowedVariableEnum.EAVE_PARSE_PACKAGE_NAME,
                    JavaCG2ElAllowedVariableEnum.EAVE_PARSE_SIMPLE_CLASS_NAME,
                    JavaCG2ElAllowedVariableEnum.EAVE_PARSE_METHOD_NAME,
                    JavaCG2ElAllowedVariableEnum.EAVE_PARSE_METHOD_ARG_NUM,
                    JavaCG2ElAllowedVariableEnum.EAVE_PARSE_FULL_METHOD,
            }, ElChecker4JarDiff.class, true, ""),
    ECE_COMPATIBILITY_CHECK_IGNORE_CLASS_REFERENCE(InputDirEnum.IDE_COMPATIBILITY.getDirName() + "/compatibility_check_ignore_class_reference.av",
            new String[]{"指定Jar兼容性检查快速模式时是否跳过记录特定的类引用关系"},
            new ElAllowedVariableInterface[]{
                    CommonElAllowedVariableEnum.EAVE_MC_ER_CLASS_NAME,
                    CommonElAllowedVariableEnum.EAVE_MC_ER_PACKAGE_NAME,
                    CommonElAllowedVariableEnum.EAVE_MC_ER_SIMPLE_CLASS_NAME,
                    CommonElAllowedVariableEnum.EAVE_MC_EE_CLASS_NAME,
                    CommonElAllowedVariableEnum.EAVE_MC_EE_PACKAGE_NAME,
                    CommonElAllowedVariableEnum.EAVE_MC_EE_SIMPLE_CLASS_NAME
            }, ElChecker4JCCClassReference.class, true, ""),
    ECE_COMPATIBILITY_CHECK_FOCUS_CLASS_REFERENCE(InputDirEnum.IDE_COMPATIBILITY.getDirName() + "/compatibility_check_focus_class_reference.av",
            new String[]{"指定Jar兼容性检查时的关注范围表达式，引用方/被引用方任一命中即纳入（优先级P2），未命中则过滤；未配置表达式时代表全部关注"},
            new ElAllowedVariableInterface[]{
                    CommonElAllowedVariableEnum.EAVE_MC_ER_CLASS_NAME,
                    CommonElAllowedVariableEnum.EAVE_MC_ER_PACKAGE_NAME,
                    CommonElAllowedVariableEnum.EAVE_MC_ER_SIMPLE_CLASS_NAME,
                    CommonElAllowedVariableEnum.EAVE_MC_EE_CLASS_NAME,
                    CommonElAllowedVariableEnum.EAVE_MC_EE_PACKAGE_NAME,
                    CommonElAllowedVariableEnum.EAVE_MC_EE_SIMPLE_CLASS_NAME
            }, ElChecker4JCCFocusClassReference.class, false, ""),
    ECE_COMPATIBILITY_CHECK_ENTRY_CLASS(InputDirEnum.IDE_COMPATIBILITY.getDirName() + "/compatibility_check_entry_class.av",
            new String[]{"指定Jar兼容性检查方法级/字段级结果向上调用链入口类是否满足要求的表达式（如包含关键字），用于确认缺失的方法/字段是否会被调用到",
                    "表达式执行结果为true代表入口类满足要求（可能会被调用到），结果文件的\"入口类满足要求\"列输出满足/不满足",
                    "链为空（未追溯到项目类）的记录不执行表达式，列输出链空；未配置表达式时列输出未配置"},
            new ElAllowedVariableInterface[]{
                    CommonElAllowedVariableEnum.EAVE_JCC_ENTRY_CLASS_NAME,
                    CommonElAllowedVariableEnum.EAVE_JCC_ENTRY_PACKAGE_NAME,
                    CommonElAllowedVariableEnum.EAVE_JCC_ENTRY_SIMPLE_CLASS_NAME
            }, ElChecker4JCCEntryClass.class, false, ""),
    ECE_COMPATIBILITY_PROJECT_CLASS_SCOPE(InputDirEnum.IDE_COMPATIBILITY.getDirName() + "/project_class_scope.av",
            new String[]{"指定项目类范围表达式；表达式结果为true代表项目类，false代表依赖类",
                    "未配置有效表达式时使用内置结构识别（war/Spring Boot/目录/内嵌 lib/`/lib/`）；留空或仅保留注释均视为未配置",
                    "表达式非空时完全由表达式决定，不再叠加其他项目类配置"},
            new ElAllowedVariableInterface[]{
                    ElAllowedVariableEnum.EAVE_JCC_PROJECT_JAR_TYPE,
                    ElAllowedVariableEnum.EAVE_JCC_PROJECT_OUTER_JAR_PATH,
                    ElAllowedVariableEnum.EAVE_JCC_PROJECT_OUTER_JAR_NAME,
                    ElAllowedVariableEnum.EAVE_JCC_PROJECT_OUTER_DIR_PATH,
                    ElAllowedVariableEnum.EAVE_JCC_PROJECT_OUTER_DIR_NAME,
                    ElAllowedVariableEnum.EAVE_JCC_PROJECT_INNER_JAR_PATH,
                    ElAllowedVariableEnum.EAVE_JCC_PROJECT_INNER_JAR_NAME,
                    ElAllowedVariableEnum.EAVE_JCC_PROJECT_INNER_DIR_NAME,
                    ElAllowedVariableEnum.EAVE_JCC_PROJECT_CLASS_PATH,
                    ElAllowedVariableEnum.EAVE_JCC_PROJECT_CLASS_NAME,
                    ElAllowedVariableEnum.EAVE_JCC_PROJECT_PACKAGE_NAME
            }, ElChecker4JCCProjectClassScope.class, false, ""),
    ECE_COMPATIBILITY_SKIP_COMPILED_PROJECT_SCOPE(InputDirEnum.IDE_COMPATIBILITY.getDirName() + "/skip_compiled_project_scope.av",
            new String[]{"指定本次构建中会重新编译的项目类范围表达式；表达式结果为true代表该类作为引用发起方时跳过兼容性检查",
                    "只跳过该类发起的引用/调用记录，不改变项目类范围，不跳过被引用类的存在性检查",
                    "留空或仅保留注释均视为未配置（不跳过）"},
            new ElAllowedVariableInterface[]{
                    ElAllowedVariableEnum.EAVE_JCC_PROJECT_JAR_TYPE,
                    ElAllowedVariableEnum.EAVE_JCC_PROJECT_OUTER_JAR_PATH,
                    ElAllowedVariableEnum.EAVE_JCC_PROJECT_OUTER_JAR_NAME,
                    ElAllowedVariableEnum.EAVE_JCC_PROJECT_OUTER_DIR_PATH,
                    ElAllowedVariableEnum.EAVE_JCC_PROJECT_OUTER_DIR_NAME,
                    ElAllowedVariableEnum.EAVE_JCC_PROJECT_INNER_JAR_PATH,
                    ElAllowedVariableEnum.EAVE_JCC_PROJECT_INNER_JAR_NAME,
                    ElAllowedVariableEnum.EAVE_JCC_PROJECT_INNER_DIR_NAME,
                    ElAllowedVariableEnum.EAVE_JCC_PROJECT_CLASS_PATH,
                    ElAllowedVariableEnum.EAVE_JCC_PROJECT_CLASS_NAME,
                    ElAllowedVariableEnum.EAVE_JCC_PROJECT_PACKAGE_NAME
            }, ElChecker4JCCSkipCompiledProjectScope.class, true, ""),
    ;

    // 配置文件名称
    private final String fileName;

    // 配置文件描述
    private final String[] descriptions;

    // 配置文件允许使用的表达式变量枚举
    private final ElAllowedVariableInterface[] elAllowedVariableEnums;

    // 用于提前执行表达式进行检查的类
    private final Class<? extends AbstractElChecker> elCheckClass;

    // 当前参数是否用于跳过数据
    private final boolean ignoreData;

    // 默认值
    private final String defaultValue;

    ElConfigEnum(String fileName, String[] descriptions, ElAllowedVariableInterface[] elAllowedVariableEnums, Class<? extends AbstractElChecker> elCheckClass,
                 boolean ignoreData, String defaultValue) {
        this.fileName = fileName;
        this.descriptions = descriptions;
        this.elAllowedVariableEnums = elAllowedVariableEnums;
        this.elCheckClass = elCheckClass;
        this.ignoreData = ignoreData;
        this.defaultValue = defaultValue;
    }

    @Override
    public String getEnumConstantName() {
        return name();
    }

    @Override
    public String getKey() {
        return fileName;
    }

    @Override
    public String[] getDescriptions() {
        return descriptions;
    }

    @Override
    public Class<? extends AbstractElChecker> getElCheckClass() {
        return elCheckClass;
    }

    @Override
    public boolean isIgnoreData() {
        return ignoreData;
    }

    @Override
    public String getConfigPrintInfo() {
        return fileName + " " + ElConfigEnum.class.getSimpleName() + "." + name();
    }

    @Override
    public String genConfigUsage() {
        return doGenConfigUsage(ConfigureWrapper.class);
    }

    @Override
    public ElAllowedVariableInterface[] getElAllowedVariableEnums() {
        return elAllowedVariableEnums;
    }

    @Override
    public String getDefaultValue() {
        return defaultValue;
    }
}
