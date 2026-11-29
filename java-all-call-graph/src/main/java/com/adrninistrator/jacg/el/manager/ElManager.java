package com.adrninistrator.jacg.el.manager;

import com.adrninistrator.jacg.common.enums.MethodCallFlagsEnum;
import com.adrninistrator.jacg.conf.enums.ConfigKeyEnum;
import com.adrninistrator.jacg.el.enums.ElAllowedVariableEnum;
import com.adrninistrator.jacg.el.enums.ElConfigEnum;
import com.adrninistrator.javacg2.conf.BaseConfigureWrapper;
import com.adrninistrator.javacg2.el.enums.interfaces.ElConfigInterface;
import com.adrninistrator.javacg2.el.handler.ElHandler;
import com.adrninistrator.javacg2.el.manager.CommonElManager;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * @author adrninistrator
 * @date 2025/8/21
 * @description: 表达式管理类
 */
public class ElManager extends CommonElManager {

    private static final Logger logger = LoggerFactory.getLogger(ElManager.class);

    public ElManager(BaseConfigureWrapper configureWrapper, ElConfigInterface[] elConfigInterfaces, String outputDirPath) {
        super(configureWrapper, elConfigInterfaces, outputDirPath);
    }

    @Override
    protected boolean chooseDebugMode(BaseConfigureWrapper configureWrapper) {
        return configureWrapper.getMainConfig(ConfigKeyEnum.CKE_EL_DEBUG_MODE);
    }

    @Override
    protected int chooseElIgnoreDataMaxLineNum(BaseConfigureWrapper configureWrapper) {
        return configureWrapper.getMainConfig(ConfigKeyEnum.CKE_EL_IGNORE_DATA_MAX_LINE_NUM);
    }

    /**
     * 检查是否需要跳过记录方法调用
     *
     * @param methodCallType   方法调用类型
     * @param callerFullMethod 调用方完整方法
     * @param calleeFullMethod 被调用方完整方法
     * @param methodCallFlags  方法调用标志
     * @return
     */
    public boolean checkIgnoreMethodCall(String methodCallType, String callerFullMethod, String calleeFullMethod, int methodCallFlags) {
        ElHandler elHandler = getElHandlerMap(ElConfigEnum.ECE_GEN_ALL_CALL_GRAPH_IGNORE_METHOD_CALL);
        Map<String, Object> usedVariableMap = elHandler.genMap4ElExecute();
        if (usedVariableMap == null) {
            return false;
        }
        Map<String, Object> displayMap = new HashMap<>();
        methodCallAddData4Type(elHandler, methodCallType, usedVariableMap, displayMap);
        methodCallAddData4CallerMethod(elHandler, callerFullMethod, usedVariableMap, displayMap);
        methodCallAddData4CalleeMethod(elHandler, calleeFullMethod, usedVariableMap, displayMap);
        List<String> methodCallFlagEnumNameList = MethodCallFlagsEnum.getAllEnumNames(methodCallFlags);
        methodCallAddData4Flags(elHandler, methodCallFlagEnumNameList, usedVariableMap, displayMap);

        if (logger.isDebugEnabled()) {
            logger.debug("方法调用标志 callerFullMethod {} calleeFullMethod {} methodCallFlags {} methodCallFlagEnumNameList {}", callerFullMethod, calleeFullMethod, methodCallFlags,
                    StringUtils.join(methodCallFlagEnumNameList, " "));
        }
        return elHandler.runExpression(usedVariableMap, displayMap);
    }

    /**
     * 为方法调用添加数据，标志
     *
     * @param elHandler
     * @param methodCallFlagEnumNameList
     * @param usedVariableMap
     * @param displayMap
     * @return true: 有使用对应表达式变量 false: 未使用对应表达式变量
     */
    private boolean methodCallAddData4Flags(ElHandler elHandler, List<String> methodCallFlagEnumNameList, Map<String, Object> usedVariableMap, Map<String, Object> displayMap) {
        displayMap.put(ElAllowedVariableEnum.EAVE_MC_FLAGS_ENUM.getVariableName(), StringUtils.join(methodCallFlagEnumNameList, " "));
        if (elHandler.checkVariableNameSpecified(ElAllowedVariableEnum.EAVE_MC_FLAGS_ENUM)) {
            usedVariableMap.put(ElAllowedVariableEnum.EAVE_MC_FLAGS_ENUM.getVariableName(), methodCallFlagEnumNameList);
            return true;
        }
        return false;
    }

    /**
     * 检查是否需要在解析Spring AOP影响方法时跳过Spring Bean
     *
     * @param springBeanClassName
     * @return
     */
    public boolean checkIgnoreSpringBean4AOP(String springBeanClassName) {
        ElHandler elHandler = getElHandlerMap(ElConfigEnum.ECE_SPRING_AOP_IGNORE_SPRING_BEAN_CLASS);
        Map<String, Object> usedVariableMap = elHandler.genMap4ElExecute();
        if (usedVariableMap == null) {
            return false;
        }
        Map<String, Object> displayMap = new HashMap<>();
        addData4Class(elHandler, usedVariableMap, displayMap, springBeanClassName);
        return elHandler.runExpression(usedVariableMap, displayMap);
    }

    /**
     * JarDiff生成方法完整调用链时判断是否需要跳过方法
     *
     * @param genCalleeGraph 生成向上的方法完整调用链还是生成向下的
     * @param fullMethod     完整方法
     * @return
     */
    public boolean checkJarDiffGenAllCallGraphIgnore(boolean genCalleeGraph, String fullMethod) {
        ElConfigEnum elConfigEnum = genCalleeGraph ? ElConfigEnum.ECE_JAR_DIFF_GEN_ALL_CALL_GRAPH_IGNORE_CALLEE : ElConfigEnum.ECE_JAR_DIFF_GEN_ALL_CALL_GRAPH_IGNORE_CALLER;
        ElHandler elHandler = getElHandlerMap(elConfigEnum);
        Map<String, Object> usedVariableMap = elHandler.genMap4ElExecute();
        if (usedVariableMap == null) {
            return false;
        }
        Map<String, Object> displayMap = new HashMap<>();
        addData4Method(elHandler, usedVariableMap, displayMap, fullMethod);
        return elHandler.runExpression(usedVariableMap, displayMap);
    }

    /**
     * Jar兼容性检查快速模式时判断是否跳过记录特定的类引用关系
     *
     * @param callerClassName
     * @param calleeClassName
     * @return
     */
    public boolean checkIgnoreJCCClassReference(String callerClassName, String calleeClassName) {
        ElHandler elHandler = getElHandlerMap(ElConfigEnum.ECE_COMPATIBILITY_CHECK_IGNORE_CLASS_REFERENCE);
        Map<String, Object> usedVariableMap = elHandler.genMap4ElExecute();
        if (usedVariableMap == null) {
            return false;
        }
        Map<String, Object> displayMap = new HashMap<>();
        methodCallAddData4CallerClass(elHandler, callerClassName, usedVariableMap, displayMap);
        methodCallAddData4CalleeClass(elHandler, calleeClassName, usedVariableMap, displayMap);

        return elHandler.runExpression(usedVariableMap, displayMap);
    }

    /**
     * Jar兼容性检查时判断类引用关系是否命中关注范围表达式
     * 引用方/被引用方任一命中即纳入（由表达式中对er/ee变量的引用决定）
     * 未配置表达式时返回true（代表全部关注）
     *
     * @param callerClassName 引用方完整类名
     * @param calleeClassName 被引用方完整类名
     * @return true: 命中关注范围或未配置表达式 false: 未命中
     */
    public boolean checkFocusJCCClassReference(String callerClassName, String calleeClassName) {
        ElHandler elHandler = getElHandlerMap(ElConfigEnum.ECE_COMPATIBILITY_CHECK_FOCUS_CLASS_REFERENCE);
        Map<String, Object> usedVariableMap = elHandler.genMap4ElExecute();
        if (usedVariableMap == null) {
            // 未配置表达式时代表全部关注
            return true;
        }
        Map<String, Object> displayMap = new HashMap<>();
        methodCallAddData4CallerClass(elHandler, callerClassName, usedVariableMap, displayMap);
        methodCallAddData4CalleeClass(elHandler, calleeClassName, usedVariableMap, displayMap);

        return elHandler.runExpression(usedVariableMap, displayMap);
    }

    /**
     * 判断是否配置了Jar兼容性检查的关注范围表达式
     *
     * @return
     */
    public boolean checkExistsJCCFocusExpression() {
        ElHandler elHandler = getElHandlerMap(ElConfigEnum.ECE_COMPATIBILITY_CHECK_FOCUS_CLASS_REFERENCE);
        return elHandler.genMap4ElExecute() != null;
    }

    /**
     * Jar兼容性检查方法级/字段级结果，判断向上调用链入口类是否满足要求（如包含关键字），用于确认缺失的方法/字段是否会被调用到
     * 需先通过 checkExistsJCCEntryExpression 判断已配置表达式，未配置时当前方法不会被调用
     *
     * @param entryClassName 向上调用链最顶层入口类完整类名
     * @return true: 入口类满足要求（可能会被调用到）
     */
    public boolean checkEntryJCCClassMatch(String entryClassName) {
        ElHandler elHandler = getElHandlerMap(ElConfigEnum.ECE_COMPATIBILITY_CHECK_ENTRY_CLASS);
        Map<String, Object> usedVariableMap = elHandler.genMap4ElExecute();
        if (usedVariableMap == null) {
            // 未配置表达式时视为不满足（正常情况调用方会先判断是否已配置）
            return false;
        }
        Map<String, Object> displayMap = new HashMap<>();
        addData4JCCEntryClass(elHandler, entryClassName, usedVariableMap, displayMap);
        return elHandler.runExpression(usedVariableMap, displayMap);
    }

    /**
     * 判断指定类是否属于项目类
     *
     * @return null: 未配置项目类范围表达式；true/false: 表达式结果
     */
    public Boolean checkProjectClassScope(String jarType, String outerJarPath, String innerJarPath,
                                          String classPath, String className) {
        return checkProjectClassScope(ElConfigEnum.ECE_COMPATIBILITY_PROJECT_CLASS_SCOPE, jarType, outerJarPath,
                innerJarPath, classPath, className);
    }

    /**
     * 判断指定类是否属于“本次会重新编译的项目类”（引用发起方跳过）
     *
     * @return null: 未配置表达式；true/false: 表达式结果
     */
    public Boolean checkSkipCompiledProjectScope(String jarType, String outerJarPath, String innerJarPath,
                                                 String classPath, String className) {
        return checkProjectClassScope(ElConfigEnum.ECE_COMPATIBILITY_SKIP_COMPILED_PROJECT_SCOPE, jarType,
                outerJarPath, innerJarPath, classPath, className);
    }

    private Boolean checkProjectClassScope(ElConfigEnum elConfigEnum, String jarType, String outerJarPath,
                                           String innerJarPath, String classPath, String className) {
        ElHandler elHandler = getElHandlerMap(elConfigEnum);
        Map<String, Object> usedVariableMap = elHandler.genMap4ElExecute();
        if (usedVariableMap == null) {
            return null;
        }
        Map<String, Object> displayMap = new HashMap<>();
        addData4ProjectClassScope(elHandler, usedVariableMap, displayMap, jarType, outerJarPath, innerJarPath, classPath, className);
        return elHandler.runExpression(usedVariableMap, displayMap);
    }

    private void addData4ProjectClassScope(ElHandler elHandler, Map<String, Object> usedVariableMap, Map<String, Object> displayMap,
                                           String jarType, String outerJarPath, String innerJarPath, String classPath, String className) {
        String normalizedOuterJarPath = normalizePath(outerJarPath);
        String outerJarName = fileName(normalizedOuterJarPath);
        String outerDirPath = parentPath(normalizedOuterJarPath);
        String outerDirName = fileName(outerDirPath);

        String normalizedInnerJarPath = normalizePath(innerJarPath);
        String innerJarName = fileName(normalizedInnerJarPath);
        String innerDirName = fileName(parentPath(normalizedInnerJarPath));

        String packageName = StringUtils.isBlank(className) ? "" : StringUtils.substringBeforeLast(className, ".");

        putProjectClassVariable(elHandler, usedVariableMap, displayMap, ElAllowedVariableEnum.EAVE_JCC_PROJECT_JAR_TYPE, jarType);
        putProjectClassVariable(elHandler, usedVariableMap, displayMap, ElAllowedVariableEnum.EAVE_JCC_PROJECT_OUTER_JAR_PATH, normalizedOuterJarPath);
        putProjectClassVariable(elHandler, usedVariableMap, displayMap, ElAllowedVariableEnum.EAVE_JCC_PROJECT_OUTER_JAR_NAME, outerJarName);
        putProjectClassVariable(elHandler, usedVariableMap, displayMap, ElAllowedVariableEnum.EAVE_JCC_PROJECT_OUTER_DIR_PATH, outerDirPath);
        putProjectClassVariable(elHandler, usedVariableMap, displayMap, ElAllowedVariableEnum.EAVE_JCC_PROJECT_OUTER_DIR_NAME, outerDirName);
        putProjectClassVariable(elHandler, usedVariableMap, displayMap, ElAllowedVariableEnum.EAVE_JCC_PROJECT_INNER_JAR_PATH, normalizedInnerJarPath);
        putProjectClassVariable(elHandler, usedVariableMap, displayMap, ElAllowedVariableEnum.EAVE_JCC_PROJECT_INNER_JAR_NAME, innerJarName);
        putProjectClassVariable(elHandler, usedVariableMap, displayMap, ElAllowedVariableEnum.EAVE_JCC_PROJECT_INNER_DIR_NAME, innerDirName);
        putProjectClassVariable(elHandler, usedVariableMap, displayMap, ElAllowedVariableEnum.EAVE_JCC_PROJECT_CLASS_PATH, classPath);
        putProjectClassVariable(elHandler, usedVariableMap, displayMap, ElAllowedVariableEnum.EAVE_JCC_PROJECT_CLASS_NAME, className);
        putProjectClassVariable(elHandler, usedVariableMap, displayMap, ElAllowedVariableEnum.EAVE_JCC_PROJECT_PACKAGE_NAME, packageName);
    }

    private void putProjectClassVariable(ElHandler elHandler, Map<String, Object> usedVariableMap, Map<String, Object> displayMap,
                                         ElAllowedVariableEnum variableEnum, String value) {
        String finalValue = value == null ? "" : value;
        displayMap.put(variableEnum.getVariableName(), finalValue);
        if (elHandler.checkVariableNameSpecified(variableEnum)) {
            usedVariableMap.put(variableEnum.getVariableName(), finalValue);
        }
    }

    private String normalizePath(String path) {
        return path == null ? "" : path.replace('\\', '/');
    }

    private String fileName(String path) {
        if (StringUtils.isBlank(path)) {
            return "";
        }
        return StringUtils.substringAfterLast(path, "/");
    }

    private String parentPath(String path) {
        if (StringUtils.isBlank(path)) {
            return "";
        }
        return StringUtils.substringBeforeLast(path, "/");
    }

    /**
     * 判断是否配置了Jar兼容性检查的向上调用链入口类表达式
     *
     * @return
     */
    public boolean checkExistsJCCEntryExpression() {
        ElHandler elHandler = getElHandlerMap(ElConfigEnum.ECE_COMPATIBILITY_CHECK_ENTRY_CLASS);
        return elHandler.genMap4ElExecute() != null;
    }
}
