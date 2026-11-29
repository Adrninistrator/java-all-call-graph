package com.adrninistrator.jacg.el.enums;

import com.adrninistrator.jacg.common.enums.MethodCallFlagsEnum;
import com.adrninistrator.javacg2.el.enums.interfaces.ElAllowedVariableInterface;
import com.adrninistrator.javacg2.exceptions.JavaCG2RuntimeException;

import java.util.List;

/**
 * @author adrninistrator
 * @date 2025/2/15
 * @description: 允许使用表达式语言的变量枚举
 */
public enum ElAllowedVariableEnum implements ElAllowedVariableInterface {

    EAVE_MC_FLAGS_ENUM("flags_enum", List.class.getSimpleName() + "<" + String.class.getSimpleName() + ">",
            new String[]{"方法调用标志枚举",
                    "指定 " + MethodCallFlagsEnum.class.getSimpleName() + " 类的常量名称，代表需要处理包含/不包含哪些标志的方法调用",
                    "如 " + MethodCallFlagsEnum.values()[0].name()},
            MethodCallFlagsEnum.genShowInfo()),
    EAVE_JCC_PROJECT_JAR_TYPE("jar_type", String.class.getSimpleName(),
            new String[]{"jar 类型", "J=jar，D=目录，JIJ=jar 中的 jar，FJ=fat jar 产物"}, new String[]{"J", "JIJ"}),
    EAVE_JCC_PROJECT_OUTER_JAR_PATH("outer_jar_path", String.class.getSimpleName(),
            new String[]{"外层 jar/war 完整路径"}, new String[]{"D:/app/app.jar"}),
    EAVE_JCC_PROJECT_OUTER_JAR_NAME("outer_jar_name", String.class.getSimpleName(),
            new String[]{"外层 jar/war 文件名"}, new String[]{"app.jar"}),
    EAVE_JCC_PROJECT_OUTER_DIR_PATH("outer_dir_path", String.class.getSimpleName(),
            new String[]{"外层 jar/war 所在目录完整路径"}, new String[]{"D:/app/apps"}),
    EAVE_JCC_PROJECT_OUTER_DIR_NAME("outer_dir_name", String.class.getSimpleName(),
            new String[]{"外层 jar/war 所在目录名"}, new String[]{"apps"}),
    EAVE_JCC_PROJECT_INNER_JAR_PATH("inner_jar_path", String.class.getSimpleName(),
            new String[]{"内嵌 jar 路径"}, new String[]{"BOOT-INF/lib/foo.jar"}),
    EAVE_JCC_PROJECT_INNER_JAR_NAME("inner_jar_name", String.class.getSimpleName(),
            new String[]{"内嵌 jar 文件名"}, new String[]{"foo.jar"}),
    EAVE_JCC_PROJECT_INNER_DIR_NAME("inner_dir_name", String.class.getSimpleName(),
            new String[]{"内嵌 jar 所在目录名"}, new String[]{"lib"}),
    EAVE_JCC_PROJECT_CLASS_PATH("class_path", String.class.getSimpleName(),
            new String[]{"类在 jar 中的路径"}, new String[]{"BOOT-INF/classes/com/example/App.class"}),
    EAVE_JCC_PROJECT_CLASS_NAME("class_name", String.class.getSimpleName(),
            new String[]{"完整类名"}, new String[]{"a.b.c.App"}),
    EAVE_JCC_PROJECT_PACKAGE_NAME("package_name", String.class.getSimpleName(),
            new String[]{"包名"}, new String[]{"a.b.c"}),
    ;

    // 变量名称
    private final String name;

    // 变量类型
    private final String type;

    // 变量说明
    private final String[] descriptions;

    // 变量值示例
    private final String[] valueExamples;

    ElAllowedVariableEnum(String name, String type, String[] descriptions, String[] valueExamples) {
        this.name = name;
        this.type = type;
        this.descriptions = descriptions;
        this.valueExamples = valueExamples;
    }

    @Override
    public String getVariableName() {
        return name;
    }

    @Override
    public String getType() {
        return type;
    }

    @Override
    public boolean isPrefixWithNum() {
        return false;
    }

    @Override
    public String[] getDescriptions() {
        return descriptions;
    }

    @Override
    public String[] getValueExamples() {
        return valueExamples;
    }

    @Override
    public String getEnumConstantName() {
        return name();
    }

    @Override
    public String toString(){
        throw new JavaCG2RuntimeException("为避免误用，当前方法不允许调用，应当使用 getVariableName 方法");
    }
}
