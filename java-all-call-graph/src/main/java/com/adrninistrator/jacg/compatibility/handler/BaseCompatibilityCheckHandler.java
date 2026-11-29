package com.adrninistrator.jacg.compatibility.handler;

import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.compatibility.SkipCompiledProjectExpression;
import com.adrninistrator.jacg.dboper.DbOperWrapper;
import com.adrninistrator.jacg.dto.compatibility.CompatibilityHandlerDto;
import com.adrninistrator.jacg.dto.compatibility.UpstreamTraceResult;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4ClassInfo;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4JarInfo;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4MethodCall;
import com.adrninistrator.jacg.el.manager.ElManager;
import com.adrninistrator.jacg.handler.annotation.AnnotationHandler;
import com.adrninistrator.jacg.handler.base.BaseHandler;
import com.adrninistrator.jacg.handler.classes.ClassInfoHandler;
import com.adrninistrator.jacg.handler.extendsimpl.JACGExtendsImplHandler;
import com.adrninistrator.jacg.handler.field.FieldInfoHandler;
import com.adrninistrator.jacg.handler.method.MethodInfoHandler;
import com.adrninistrator.jacg.handler.methodcall.MethodCallHandler;
import com.adrninistrator.javacg2.common.JavaCG2CommonNameConstants;
import com.adrninistrator.javacg2.util.JavaCG2ClassMethodUtil;
import com.adrninistrator.javacg2.util.JavaCG2Util;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * @author adrninistrator
 * @date 2025/8/5
 * @description: 检查被调用类、方法、字段的处理类基类
 */
public abstract class BaseCompatibilityCheckHandler extends BaseHandler {

    private static final Logger logger = LoggerFactory.getLogger(BaseCompatibilityCheckHandler.class);

    protected final ClassInfoHandler classInfoHandler;
    protected final MethodInfoHandler methodInfoHandler;
    protected final MethodCallHandler methodCallHandler;
    protected final JACGExtendsImplHandler extendsImplHandler;
    protected final FieldInfoHandler fieldInfoHandler;
    protected final AnnotationHandler annotationHandler;

    protected List<DbOperWrapper> otherDbOperWrapperList;
    protected List<CompatibilityHandlerDto> compatibilityHandlerDtoList;

    // 类存在性内存集合（init() 中一次性加载主库+环境库类名）
    protected Set<String> allClassNameSet;

    protected String currentOutputDirPath;

    protected Map<Integer, WriteDbData4JarInfo> jarInfoMap;

    // “本次会重新编译的项目类”跳过表达式（懒加载；未配置时为null）
    private SkipCompiledProjectExpression skipCompiledProjectExpression;
    private boolean skipCompiledProjectExpressionInitialized;
    private final Map<String, Boolean> skipCompiledProjectCallerCache = new HashMap<>();

    public BaseCompatibilityCheckHandler(ConfigureWrapper configureWrapper) {
        super(configureWrapper);

        classInfoHandler = new ClassInfoHandler(dbOperWrapper);
        methodInfoHandler = new MethodInfoHandler(dbOperWrapper);
        methodCallHandler = new MethodCallHandler(dbOperWrapper);
        extendsImplHandler = new JACGExtendsImplHandler(dbOperWrapper);
        fieldInfoHandler = new FieldInfoHandler(dbOperWrapper);
        annotationHandler = new AnnotationHandler(dbOperWrapper);
    }

    public BaseCompatibilityCheckHandler(DbOperWrapper dbOperWrapper) {
        super(dbOperWrapper);

        classInfoHandler = new ClassInfoHandler(dbOperWrapper);
        methodInfoHandler = new MethodInfoHandler(dbOperWrapper);
        methodCallHandler = new MethodCallHandler(dbOperWrapper);
        extendsImplHandler = new JACGExtendsImplHandler(dbOperWrapper);
        fieldInfoHandler = new FieldInfoHandler(dbOperWrapper);
        annotationHandler = new AnnotationHandler(dbOperWrapper);
    }

    // 初始化
    public void init() {
        compatibilityHandlerDtoList = new ArrayList<>(otherDbOperWrapperList.size() + 1);
        compatibilityHandlerDtoList.add(new CompatibilityHandlerDto(classInfoHandler, methodInfoHandler, extendsImplHandler, fieldInfoHandler));
        if (!otherDbOperWrapperList.isEmpty()) {
            for (DbOperWrapper otherDbOperWrapper : otherDbOperWrapperList) {
                ClassInfoHandler otherClassInfoHandler = new ClassInfoHandler(otherDbOperWrapper);
                MethodInfoHandler otherMethodInfoHandler = new MethodInfoHandler(otherDbOperWrapper);
                JACGExtendsImplHandler otherExtendsImplHandler = new JACGExtendsImplHandler(otherDbOperWrapper);
                FieldInfoHandler otherFieldInfoHandler = new FieldInfoHandler(otherDbOperWrapper);
                compatibilityHandlerDtoList.add(new CompatibilityHandlerDto(otherClassInfoHandler, otherMethodInfoHandler, otherExtendsImplHandler, otherFieldInfoHandler));
            }
        }

        /*
            类存在性内存集合：
            一次性加载主库+环境库的 class_info 类名，替代逐类查库，用于类级/方法级检查的存在性判断
         */
        Set<String> classNameSet = new HashSet<>();
        for (CompatibilityHandlerDto compatibilityHandlerDto : compatibilityHandlerDtoList) {
            classNameSet.addAll(compatibilityHandlerDto.getClassInfoHandler().queryAllClassName());
        }
        allClassNameSet = classNameSet;
        logger.info("兼容性检查类存在性内存集合已加载，类数 {}", classNameSet.size());
    }

    /*
        向上调用链入口类满足要求表达式（ECE_COMPATIBILITY_CHECK_ENTRY_CLASS）判定结果缓存
        key: 入口类完整类名
        value: 是否满足要求（同一入口类判定结果固定）
     */
    private final Map<String, Boolean> entryClassMatchCache = new HashMap<>();

    // 是否配置了入口类表达式（null代表未初始化，首次判定时初始化）
    private Boolean entryExpressionConfigured;

    /**
     * 生成向上调用链入口类满足要求的判定结果（写入结果文件的"入口类满足要求"列）
     * 链为空（未追溯到项目类）时不执行表达式，返回链空；未配置表达式时返回未配置
     *
     * @param elManager    兼容性检查忽略EL管理器（null时不执行表达式）
     * @param traceResult  向上追溯结果
     * @return 满足 / 不满足 / 链空 / 未配置
     */
    protected String genEntryClassMatchResult(ElManager elManager, UpstreamTraceResult traceResult) {
        if (!traceResult.isHit()) {
            // 链为空（未追溯到项目类），不会被项目代码调用到
            return "链空";
        }
        if (entryExpressionConfigured == null) {
            entryExpressionConfigured = elManager != null && elManager.checkExistsJCCEntryExpression();
        }
        if (!entryExpressionConfigured) {
            return "未配置";
        }
        String entryClassName = traceResult.getTopClassName();
        Boolean cachedResult = entryClassMatchCache.get(entryClassName);
        if (cachedResult == null) {
            cachedResult = elManager.checkEntryJCCClassMatch(entryClassName);
            entryClassMatchCache.put(entryClassName, cachedResult);
        }
        return cachedResult ? "满足" : "不满足";
    }

    /**
     * 判断方法调用行的调用方是否属于“本次会重新编译的项目类”，命中时跳过该调用行。
     * 只影响引用发起方；未配置 skip_compiled_project_scope.av 时恒为 false。
     */
    protected boolean isSkipCompiledProjectCaller(WriteDbData4MethodCall methodCall) {
        if (methodCall == null) {
            return false;
        }
        if (!skipCompiledProjectExpressionInitialized) {
            skipCompiledProjectExpressionInitialized = true;
            skipCompiledProjectExpression = SkipCompiledProjectExpression.from(configureWrapper, currentOutputDirPath);
        }
        if (skipCompiledProjectExpression == null || !skipCompiledProjectExpression.isConfigured()) {
            return false;
        }
        String callerClassName = JavaCG2ClassMethodUtil.getClassNameFromMethod(methodCall.getCallerFullMethod());
        Boolean cached = skipCompiledProjectCallerCache.get(callerClassName);
        if (cached != null) {
            return cached;
        }
        WriteDbData4JarInfo jarInfo = jarInfoMap == null ? null : jarInfoMap.get(methodCall.getCallerJarNum());
        String classPath = "";
        WriteDbData4ClassInfo classInfo = classInfoHandler.queryClassInfoByClassName(callerClassName);
        if (classInfo != null) {
            classPath = classInfo.getClassPathInJar();
        }
        boolean skip = skipCompiledProjectExpression.isSkipClass(
                jarInfo == null ? "" : jarInfo.getJarType(),
                jarInfo == null ? "" : jarInfo.getJarFullPath(),
                jarInfo == null ? "" : jarInfo.getInnerJarPath(),
                classPath, callerClassName);
        skipCompiledProjectCallerCache.put(callerClassName, skip);
        return skip;
    }

    // 检查指定的类是否存在
    protected boolean checkClassExists(String className) {
        // javacg2 新增的字段/方法类型引用会包含 void/原始类型/数组，这类不是“类”，不报缺失
        if (com.adrninistrator.jacg.compatibility.nodb.CompatNoDbIndex.isPrimitiveOrArray(className)) {
            return true;
        }
        // 使用主库+环境库的类名集合直接判定（与逐库查询语义一致）
        return allClassNameSet.contains(className);
    }

    /**
     * 检查类是否间接或直接继承或实现了另一个类
     *
     * @param upwardClassName   父类或接口
     * @param downwardClassName 子类或实现类
     * @return
     */
    protected boolean checkExtendsImplClass(String upwardClassName, String downwardClassName) {
        if (JavaCG2CommonNameConstants.CLASS_NAME_OBJECT.equals(upwardClassName)) {
            // 判断是否为Object的子类时，默认为是
            return true;
        }

        // 记录子类或实现类，及间接或直接继承或实现的父类或接口类名
        List<String> allExtendsImplClassNameList = new ArrayList<>();
        // 首先添加子类或实现类类名开始处理
        allExtendsImplClassNameList.add(downwardClassName);

        // 从当前数据库开始，到其他数据库，查询指定类的所有父类与实现接口
        for (CompatibilityHandlerDto compatibilityHandlerDto : compatibilityHandlerDtoList) {
            // 记录需要处理的类的队列，假如同时对allExtendsImplClassNameList进行增加和遍历会有并发问题
            ArrayDeque<String> deque = new ArrayDeque<>(allExtendsImplClassNameList);

            JACGExtendsImplHandler tmpExtendsImplHandler = compatibilityHandlerDto.getExtendsImplHandler();
            while (!deque.isEmpty()) {
                String className = deque.removeFirst();
                List<String> allSuperClassesAndInterfacesNameList = tmpExtendsImplHandler.queryAllSuperClassesAndInterfacesName(className);
                if (JavaCG2Util.isCollectionEmpty(allSuperClassesAndInterfacesNameList)) {
                    continue;
                }
                for (String superClassesAndInterfacesName : allSuperClassesAndInterfacesNameList) {
                    if (superClassesAndInterfacesName.equals(upwardClassName)) {
                        // 子类或实现类有继承或实现父类或接口
                        return true;
                    }
                    if (!allExtendsImplClassNameList.contains(superClassesAndInterfacesName)) {
                        // 记录继承或实现的父类或接口类名，继续处理
                        allExtendsImplClassNameList.add(superClassesAndInterfacesName);
                        deque.add(superClassesAndInterfacesName);
                    }
                }
            }
        }
        return false;
    }

    /**
     * 查询指定的类上@ConditionalOnClass注解的属性值用于显示的字符串
     *
     * @param className
     * @return
     */
    protected String queryConditionalOnClassValueStr(String className) {
        // 守护判定逻辑已抽为公用（AnnotationHandler.queryConditionalOnClassValueStr），此处委托以兼容原有子类调用
        return annotationHandler.queryConditionalOnClassValueStr(className);
    }

    /**
     * 查询指定的类上@ConditionalOnClass注解的属性值列表
     *
     * @param className
     * @return
     */
    protected List<String> queryConditionalOnClassValueList(String className) {
        // 守护判定逻辑已抽为公用（AnnotationHandler.queryConditionalOnClassValueList），此处委托以兼容原有子类调用
        return annotationHandler.queryConditionalOnClassValueList(className);
    }

    /**
     * 使用H2数据库时使用只读模式
     *
     * @return
     */
    @Override
    protected boolean useReadOnlyMode() {
        return true;
    }

    public void setOtherDbOperWrapperList(List<DbOperWrapper> otherDbOperWrapperList) {
        this.otherDbOperWrapperList = otherDbOperWrapperList;
    }

    public void setCurrentOutputDirPath(String currentOutputDirPath) {
        this.currentOutputDirPath = currentOutputDirPath;
    }

    public void setJarInfoMap(Map<Integer, WriteDbData4JarInfo> jarInfoMap) {
        this.jarInfoMap = jarInfoMap;
    }
}
