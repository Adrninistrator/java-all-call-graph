package com.adrninistrator.jacg.compatibility.handler;


import com.adrninistrator.jacg.common.DC;
import com.adrninistrator.jacg.common.JACGConstants;
import com.adrninistrator.jacg.common.enums.DbTableInfoEnum;
import com.adrninistrator.jacg.common.enums.SqlKeyEnum;
import com.adrninistrator.jacg.compatibility.CompilerProductNoiseRule;
import com.adrninistrator.jacg.compatibility.ReachabilityColumnFormatter;
import com.adrninistrator.jacg.compatibility.trace.ClassUpstreamTracer;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.dto.compatibility.CompatibilityHandlerDto;
import com.adrninistrator.jacg.dto.compatibility.UpstreamTraceResult;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4FieldInfo;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4FieldUsageOther;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4JarInfo;
import com.adrninistrator.jacg.el.manager.ElManager;
import com.adrninistrator.jacg.handler.dto.classes.ClassNameAndType;
import com.adrninistrator.jacg.handler.field.FieldInfoHandler;
import com.adrninistrator.jacg.handler.querybypage.QueryByPageHandler;
import com.adrninistrator.jacg.handler.querybypage.callback.QueryByPageCallBack;
import com.adrninistrator.jacg.writer.WriterSupportHeader;
import com.adrninistrator.javacg2.common.JavaCG2Constants;
import com.adrninistrator.javacg2.common.enums.JavaCG2YesNoEnum;
import com.adrninistrator.javacg2.util.JavaCG2ByteCodeUtil;
import com.adrninistrator.javacg2.util.JavaCG2ClassMethodUtil;
import com.adrninistrator.javacg2.util.JavaCG2Util;
import org.apache.commons.io.IOUtils;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.File;
import java.io.IOException;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * @author adrninistrator
 * @date 2025/8/6
 * @description: 检查被其他类使用的字段的处理类
 */
public class UsedOtherFieldCheckHandler extends BaseCompatibilityCheckHandler implements QueryByPageCallBack<String> {
    private static final Logger logger = LoggerFactory.getLogger(UsedOtherFieldCheckHandler.class);

    // 被使用字段所在类未找到结果文件（该类记录与类级检查结果重复，单独成文件便于人工查看与交叉核对）
    public static final String FILE_NAME_CLASS_NOT_FOUND = "c.1.被使用字段所在类未找到" + JavaCG2Constants.EXT_MD;
    // 被使用字段存在问题结果文件
    public static final String FILE_NAME = "c.2.被使用字段存在问题" + JavaCG2Constants.EXT_MD;
    // 编译期常量疑似结果文件（命中常量内联启发式的记录降级至此，不进入c.2，保留审计痕迹）
    public static final String FILE_NAME_COMPILER_PRODUCT = "c.3.被使用字段为编译期常量疑似" + JavaCG2Constants.EXT_MD;
    public static final String[] FILE_HEADER_ARRAY = new String[]{
            "问题描述",
            "使用字段的方法",
            "使用字段的方法返回类型",
            "使用字段的类名",
            "使用字段代码行号",
            "使用字段的类所在jar文件路径",
            "使用字段的类所在jar文件内部路径",
            "被使用字段所在类",
            "被使用字段名称",
            "被使用字段类型",
            "被使用字段所在jar文件路径",
            "被使用字段所在jar文件内部路径",
            // 使用字段的方法的向上调用链（确认缺失字段是否会被调用到）
            "项目类依赖链（最顶层项目类>…>直接引用方>被使用字段所在类）",
            // 向上调用链入口类是否满足要求（如包含关键字）
            "入口类满足要求",
            // 方法级调用点可达性（与 b.2 同口径）
            "调用点可达性(自动)",
            // 可达性终点/路径证据（与 query_call_chain 同口径）
            "终点类型",
            "终点方法",
            "终点依据",
            "路径深度",
            "路径"
    };
    public static final String FILE_HEADER = StringUtils.join(FILE_HEADER_ARRAY, JavaCG2Constants.FLAG_TAB);

    // 被使用字段所在类未找到的问题描述（该类记录写入单独的结果文件）
    public static final String REASON_FIELD_IN_CLASS_NOT_FOUND = "被使用字段所在的类未找到";

    // 编译期常量内联疑似的问题描述（命中启发式规则的记录降级到c.3）
    public static final String REASON_CONSTANT_INLINE_SUSPECT = "被使用字段疑似编译期常量内联（字段名全大写+静态访问+基本类型或String类型），编译时已内联为字面量，运行时通常无影响";

    // 被使用字段所在类未找到结果文件的Writer
    private WriterSupportHeader classNotFoundWriter;

    // 被使用字段存在问题结果文件的Writer
    private WriterSupportHeader writer;

    // 编译期常量疑似结果文件的Writer
    private WriterSupportHeader compilerProductWriter;

    // 编译器产物噪音规则开关（compat.noise.rule，默认true；关闭时行为与旧版一致）
    private boolean compilerProductNoiseRuleEnabled;

    // 兼容性检查忽略EL管理器（与类级检查使用同一忽略表达式，er=使用字段的类，ee=被使用字段所在类）
    private ElManager elManager;

    // 类向上追溯器（生成使用字段的方法的向上调用链，确认缺失字段是否会被调用到）
    private ClassUpstreamTracer upstreamTracer;

    // 方法级调用点可达性缓存（methodHash → 判定文本）
    private final Map<String, String> methodReachabilityCache = new HashMap<>();

    // c.2 终点/路径列生成器（懒初始化，仅完整主库检查模式使用）
    private DbReachabilityColumnGenerator reachabilityColumnGenerator;

    private DbReachabilityColumnGenerator getReachabilityColumnGenerator() {
        if (reachabilityColumnGenerator == null) {
            reachabilityColumnGenerator = new DbReachabilityColumnGenerator(dbOperWrapper, configureWrapper);
        }
        return reachabilityColumnGenerator;
    }

    /*
        被使用字段存在性查询结果缓存（与方法级存在性缓存同构）
        key: 被使用字段所在类名+字段名+字段类型
        value: 查询到的字段信息；未查询到时为 FIELD_INFO_NOT_EXISTS 占位对象
        （同一字段被多个方法使用时存在性查询结果固定，缓存后避免重复查库及父类/接口遍历）
     */
    private final Map<String, WriteDbData4FieldInfo> usedFieldExistsCache = new HashMap<>();

    // 被使用字段不存在的缓存占位对象
    private static final WriteDbData4FieldInfo FIELD_INFO_NOT_EXISTS = new WriteDbData4FieldInfo();

    // 代表当前查询的唯一类名
    private String currentFieldInSimpleClassName = null;

    public UsedOtherFieldCheckHandler(ConfigureWrapper configureWrapper) {
        super(configureWrapper);
    }

    // 检查被其他类使用的字段（"被使用字段所在类未找到"与"编译期常量疑似"各自单独成文件，其余写入被使用字段存在问题文件）
    public boolean check() {
        // 读取编译器产物噪音规则开关（默认true，关闭时行为与旧版一致）
        compilerProductNoiseRuleEnabled = configureWrapper.getMainConfig(com.adrninistrator.jacg.conf.enums.ConfigCompatKeyEnum.CKE_COMPAT_NOISE_RULE);
        String classNotFoundFilePath;
        String issueFilePath;
        String compilerProductFilePath;
        try {
            classNotFoundFilePath = currentOutputDirPath + File.separator + FILE_NAME_CLASS_NOT_FOUND;
            issueFilePath = currentOutputDirPath + File.separator + FILE_NAME;
            compilerProductFilePath = currentOutputDirPath + File.separator + FILE_NAME_COMPILER_PRODUCT;
            classNotFoundWriter = new WriterSupportHeader(classNotFoundFilePath, FILE_HEADER);
            writer = new WriterSupportHeader(issueFilePath, FILE_HEADER);
            compilerProductWriter = new WriterSupportHeader(compilerProductFilePath, FILE_HEADER);
            if (!QueryByPageHandler.queryAndHandle(this, 0)) {
                return false;
            }
        } catch (Exception e) {
            logger.error("error ", e);
            return false;
        } finally {
            IOUtils.closeQuietly(classNotFoundWriter);
            IOUtils.closeQuietly(writer);
            IOUtils.closeQuietly(compilerProductWriter);
        }
        // 非空结果文件转换为Excel
        if (new File(classNotFoundFilePath).isFile() && new File(classNotFoundFilePath).length() > 0
                && !textFileToExcel(classNotFoundFilePath)) {
            return false;
        }
        if (new File(compilerProductFilePath).isFile() && new File(compilerProductFilePath).length() > 0
                && !textFileToExcel(compilerProductFilePath)) {
            return false;
        }
        return !(new File(issueFilePath).isFile() && new File(issueFilePath).length() > 0) || textFileToExcel(issueFilePath);
    }

    @Override
    public int queryCurrentEndId(int currentStartId, Object... argsByPage) {
        // 当前方法的返回值不需要使用，返回任意值
        return 0;
    }

    @Override
    public List<String> queryDataByPage(int currentStartId, int currentEndId, boolean lastQuery, Object... argsByPage) {
        List<String> list;
        if (currentFieldInSimpleClassName == null) {
            // 首次查询
            SqlKeyEnum sqlKeyEnum = SqlKeyEnum.FUO_QUERY_SIMPLE_CLASS_NAME_FIRST;
            String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
            if (sql == null) {
                sql = "select distinct(" + DC.FUO_FIELD_IN_SIMPLE_CLASS_NAME + ")" +
                        " from " + DbTableInfoEnum.DTIE_FIELD_USAGE_OTHER.getTableName() +
                        " order by " + DC.FUO_FIELD_IN_SIMPLE_CLASS_NAME +
                        " limit ?";
                sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
            }
            list = dbOperator.queryListOneColumn(sql, String.class, JACGConstants.DB_PAGE_HANDLE_SIZE);
        } else {
            // 非首次查询
            SqlKeyEnum sqlKeyEnum = SqlKeyEnum.FUO_QUERY_SIMPLE_CLASS_NAME_BY_PAGE;
            String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
            if (sql == null) {
                sql = "select distinct(" + DC.FUO_FIELD_IN_SIMPLE_CLASS_NAME + ")" +
                        " from " + DbTableInfoEnum.DTIE_FIELD_USAGE_OTHER.getTableName() +
                        " where " + DC.FUO_FIELD_IN_SIMPLE_CLASS_NAME + " > ?" +
                        " order by " + DC.FUO_FIELD_IN_SIMPLE_CLASS_NAME +
                        " limit ?";
                sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
            }
            list = dbOperator.queryListOneColumn(sql, String.class, currentFieldInSimpleClassName, JACGConstants.DB_PAGE_HANDLE_SIZE);
        }

        if (!JavaCG2Util.isCollectionEmpty(list)) {
            // 查询结果非空，修改当前查询的唯一类名
            currentFieldInSimpleClassName = list.get(list.size() - 1);
        }
        return list;
    }

    @Override
    public boolean handleDataList(List<String> dataList, Object... argsByPage) throws Exception {
        for (String fieldInSimpleClassName : dataList) {
            // 查询字段在其他类被使用的类完整类名
            String fieldInClassName = dbOperWrapper.queryClassNameBySimple(fieldInSimpleClassName);

            // 处理一个字段在其他类被使用的类
            handleOneClass(fieldInClassName, fieldInSimpleClassName);
        }
        return true;
    }

    // 查询结果为空时需要结束循环查询
    @Override
    public boolean exitWhenQueryEmpty() {
        return true;
    }

    // 处理一个字段被其他类使用的类
    private void handleOneClass(String fieldInClassName, String fieldInSimpleClassName) throws IOException {
        // 检查类是否存在
        boolean calleeClassExists = checkClassExists(fieldInClassName);
        Integer startRecordId = null;
        while (true) {
            // 分页查询被其他类使用的字段使用情况
            List<WriteDbData4FieldUsageOther> fieldUsageOtherList = fieldInfoHandler.queryFieldUsageOtherByPageSCN(fieldInSimpleClassName, startRecordId,
                    JACGConstants.DB_PAGE_HANDLE_SIZE);
            if (fieldUsageOtherList.isEmpty()) {
                break;
            }
            // 修改起始call_id为本次查询到的最后一条
            startRecordId = fieldUsageOtherList.get(fieldUsageOtherList.size() - 1).getRecordId();
            if (!calleeClassExists) {
                // 类不存在
                for (WriteDbData4FieldUsageOther fieldUsageOther : fieldUsageOtherList) {
                    // 记录存在问题的被使用字段
                    recordErrorUsedField(fieldUsageOther, REASON_FIELD_IN_CLASS_NOT_FOUND);
                }
            } else {
                // 类存在
                for (WriteDbData4FieldUsageOther fieldUsageOther : fieldUsageOtherList) {
                    // 检查被使用的字段是否存在
                    WriteDbData4FieldInfo fieldInfo = checkUsedFieldExists(fieldUsageOther);
                    if (fieldInfo == null) {
                        continue;
                    }

                    // 检查存在的字段
                    checkExistedField(fieldUsageOther, fieldInfo);
                }
            }

            if (fieldUsageOtherList.size() < JACGConstants.DB_PAGE_HANDLE_SIZE) {
                break;
            }
        }
    }

    /**
     * 检查被使用字段是否存在（结果按"字段所在类名+字段名+字段类型"缓存，与方法级存在性缓存同构：
     * 同一字段被多个方法使用时只查一次库及父类/接口遍历）
     *
     * @param fieldUsageOther 使用其他类中字段的使用情况对象
     * @return
     */
    private WriteDbData4FieldInfo checkUsedFieldExists(WriteDbData4FieldUsageOther fieldUsageOther) throws IOException {
        // 先查存在性缓存（同一字段的查询结果固定）
        String fieldKey = fieldUsageOther.getFieldInClassName() + JavaCG2Constants.FLAG_TAB
                + fieldUsageOther.getFieldName() + JavaCG2Constants.FLAG_TAB + fieldUsageOther.getFieldType();
        WriteDbData4FieldInfo cachedFieldInfo = usedFieldExistsCache.get(fieldKey);
        if (cachedFieldInfo != null) {
            if (cachedFieldInfo != FIELD_INFO_NOT_EXISTS) {
                return cachedFieldInfo;
            }
            // 缓存为不存在的占位对象：按调用点记录问题
            recordFieldNotFoundError(fieldUsageOther);
            return null;
        }

        List<String> classList = new ArrayList<>();
        // 从当前类到父类/接口开始尝试，判断对应字段是否存在
        classList.add(fieldUsageOther.getFieldInClassName());
        for (CompatibilityHandlerDto compatibilityHandlerDto : compatibilityHandlerDtoList) {
            FieldInfoHandler tmpFieldInfoHandler = compatibilityHandlerDto.getFieldInfoHandler();
            List<ClassNameAndType> superClassNameAndTypeList = new ArrayList<>();
            for (String className : classList) {
                // 查询字段，若在当前类中未查找到，则在父类与接口中查找
                WriteDbData4FieldInfo fieldInfo = tmpFieldInfoHandler.queryFieldExactSuperInterface(className, fieldUsageOther.getFieldName(), fieldUsageOther.getFieldType(),
                        superClassNameAndTypeList);
                if (fieldInfo != null) {
                    usedFieldExistsCache.put(fieldKey, fieldInfo);
                    return fieldInfo;
                }
            }
            // 添加父类/接口
            for (ClassNameAndType classNameAndType : superClassNameAndTypeList) {
                if (!classList.contains(classNameAndType.getClassName())) {
                    classList.add(classNameAndType.getClassName());
                }
            }
        }
        // 未找到：缓存不存在占位对象，按调用点记录问题
        usedFieldExistsCache.put(fieldKey, FIELD_INFO_NOT_EXISTS);
        // 记录存在问题的被使用字段
        recordFieldNotFoundError(fieldUsageOther);
        return null;
    }

    /*
        记录未找到的被使用字段：先判定常量内联疑似规则（字段名全大写+静态访问+基本类型/String，编译期已内联为字面量）
        命中时记录降级到c.3（不进入c.2），保留审计痕迹
     */
    private void recordFieldNotFoundError(WriteDbData4FieldUsageOther fieldUsageOther) throws IOException {
        String reason = "未找到被使用的字段";
        if (compilerProductNoiseRuleEnabled && CompilerProductNoiseRule.isConstantInlineSuspect(fieldUsageOther.getFieldName(),
                fieldUsageOther.getFieldType(), JavaCG2YesNoEnum.isYes(fieldUsageOther.getStaticFlag()))) {
            reason = REASON_CONSTANT_INLINE_SUSPECT;
            logger.info("被使用字段命中常量内联疑似规则，记录降级到c.3: {}.{}",
                    fieldUsageOther.getFieldInClassName(), fieldUsageOther.getFieldName());
        }
        recordErrorUsedField(fieldUsageOther, reason);
    }

    // 检查存在的字段
    private void checkExistedField(WriteDbData4FieldUsageOther fieldUsageOther, WriteDbData4FieldInfo fieldInfo) throws IOException {
        String callerClassName = fieldUsageOther.getClassName();
        String calleeClassName = fieldUsageOther.getFieldInClassName();
        // 检查字段修饰符
        if (JavaCG2ByteCodeUtil.isPrivate(fieldInfo.getModifiers())) {
            // 检查是否为当前类调用，或内部类调用
            if (!callerClassName.equals(calleeClassName)
                    && !classInfoHandler.checkInnerClassAny(callerClassName, calleeClassName)) {
                // 记录存在问题的被使用字段
                recordErrorUsedField(fieldUsageOther, "被使用的字段为private字段，无法被其他类调用");
            }
        } else if (JavaCG2ByteCodeUtil.isProtected(fieldInfo.getModifiers())) {
            if (!callerClassName.equals(calleeClassName)
                    && !JavaCG2ClassMethodUtil.checkSamePackage(fieldInfo.getClassName(), callerClassName)
                    && !checkExtendsImplClass(calleeClassName, callerClassName)
                    && !checkExtendsImplClass(fieldInfo.getClassName(), callerClassName)) {
                // 记录存在问题的被使用字段
                recordErrorUsedField(fieldUsageOther, "被使用的字段为protected字段，调用字段不满足以下任意情况：1、相同的类，2、相同包中的类，3、子类或实现类");
            }
        } else if (!JavaCG2ByteCodeUtil.isPublic(fieldInfo.getModifiers())) {
            if (!callerClassName.equals(calleeClassName)
                    && !JavaCG2ClassMethodUtil.checkSamePackage(calleeClassName, callerClassName)) {
                // 记录存在问题的被使用字段
                recordErrorUsedField(fieldUsageOther, "被使用的字段修饰符为default，调用字段不满足以下任意情况：1、相同的类，2、相同包中的类");
            }
        }

        // 检查字段是否静态/非静态
        if (JavaCG2YesNoEnum.isYes(fieldUsageOther.getStaticFlag()) && !JavaCG2YesNoEnum.isYes(fieldInfo.getStaticFlag())) {
            // 记录存在问题的被使用字段
            recordErrorUsedField(fieldUsageOther, "被使用的字段编译时属于静态字段，但目前是非静态字段");
        } else if (!JavaCG2YesNoEnum.isYes(fieldUsageOther.getStaticFlag()) && JavaCG2YesNoEnum.isYes(fieldInfo.getStaticFlag())) {
            // 记录存在问题的被使用字段
            recordErrorUsedField(fieldUsageOther, "被使用的字段编译时属于非静态字段，但目前是静态字段");
        }
    }

    // 记录存在问题的被使用字段（"被使用字段所在类未找到"写入单独文件，其余写入被使用字段存在问题文件）
    private void recordErrorUsedField(WriteDbData4FieldUsageOther fieldUsageOther, String reason) throws IOException {
        // 命中忽略表达式时跳过（与类级检查使用同一忽略表达式与变量语义：er=使用字段的类，ee=被使用字段所在类）
        if (elManager != null && elManager.checkIgnoreJCCClassReference(fieldUsageOther.getClassName(), fieldUsageOther.getFieldInClassName())) {
            return;
        }

        // 向上追溯使用字段的类是否被项目类依赖（生成依赖链，确认缺失字段是否会被调用到）
        String dependencyChain = "";
        String entryMatchResult = "链空";
        if (upstreamTracer != null) {
            String callerSimpleClassName = dbOperWrapper.querySimpleClassName(fieldUsageOther.getClassName());
            UpstreamTraceResult traceResult = upstreamTracer.trace(callerSimpleClassName);
            if (traceResult.isHit()) {
                dependencyChain = traceResult.genHitChainFullClassName() + ">" + fieldUsageOther.getFieldInClassName();
                entryMatchResult = genEntryClassMatchResult(elManager, traceResult);
            }
        }

        WriteDbData4JarInfo classJarInfo = jarInfoMap.get(fieldUsageOther.getClassJarNum());
        String fieldJarPath = "";
        String fieldJarInnerPath = "";
        if (fieldUsageOther.getFieldJarNum() != null) {
            WriteDbData4JarInfo calleeJarInfo = jarInfoMap.get(fieldUsageOther.getFieldJarNum());
            fieldJarPath = calleeJarInfo.getJarFullPath();
            fieldJarInnerPath = calleeJarInfo.getInnerJarPath();
        }
        WriterSupportHeader targetWriter;
        if (REASON_FIELD_IN_CLASS_NOT_FOUND.equals(reason)) {
            // 被使用字段所在类未找到：写入c.1
            targetWriter = classNotFoundWriter;
        } else if (REASON_CONSTANT_INLINE_SUSPECT.equals(reason)) {
            // 常量内联疑似：写入c.3
            targetWriter = compilerProductWriter;
        } else {
            // 其余问题：写入c.2
            targetWriter = writer;
        }
        // 仅 c.2（字段问题）生成终点/路径列；c.1/c.3 保持空列
        boolean needPath = !REASON_FIELD_IN_CLASS_NOT_FOUND.equals(reason) && !REASON_CONSTANT_INLINE_SUSPECT.equals(reason);
        String[] reachabilityColumns = needPath ? getReachabilityColumnGenerator().gen(fieldUsageOther.getFullMethod())
                : ReachabilityColumnFormatter.EMPTY_COLUMNS;
        targetWriter.writeDataInLine(
                reason,
                fieldUsageOther.getFullMethod(),
                fieldUsageOther.getMethodReturnType(),
                fieldUsageOther.getClassName(),
                String.valueOf(fieldUsageOther.getLineNumber()),
                classJarInfo.getJarFullPath(),
                classJarInfo.getInnerJarPath(),
                fieldUsageOther.getFieldInClassName(),
                fieldUsageOther.getFieldName(),
                fieldUsageOther.getFieldType(),
                fieldJarPath,
                fieldJarInnerPath,
                dependencyChain,
                entryMatchResult,
                traceMethodReachability(fieldUsageOther.getMethodHash()),
                reachabilityColumns[0],
                reachabilityColumns[1],
                reachabilityColumns[2],
                reachabilityColumns[3],
                reachabilityColumns[4]
        );
    }

    /**
     * 方法级调用点可达性：从字段使用点所在方法沿 method_call 向上追溯，命中应用 jar 调用方即“项目类可达”
     */
    private String traceMethodReachability(String methodHash) {
        return MethodReachabilityTracer.trace(methodHash, methodCallHandler, jarInfoMap, methodReachabilityCache);
    }

    /**
     * 设置兼容性检查忽略EL管理器（与类级检查使用同一忽略表达式，er=使用字段的类，ee=被使用字段所在类）
     *
     * @param elManager 兼容性检查忽略EL管理器
     */
    public void setElManager(ElManager elManager) {
        this.elManager = elManager;
    }

    /**
     * 设置类向上追溯器（生成使用字段的方法的向上调用链，确认缺失字段是否会被调用到）
     *
     * @param upstreamTracer 类向上追溯器
     */
    public void setUpstreamTracer(ClassUpstreamTracer upstreamTracer) {
        this.upstreamTracer = upstreamTracer;
    }

    /**
     * 需要生成excel文件
     *
     * @return
     */
    @Override
    protected boolean needGenerateExcel() {
        return true;
    }
}
