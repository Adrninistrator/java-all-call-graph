package com.adrninistrator.jacg.compatibility.handler;

import com.adrninistrator.jacg.common.DC;
import com.adrninistrator.jacg.common.JACGCommonNameConstants;
import com.adrninistrator.jacg.common.JACGConstants;
import com.adrninistrator.jacg.common.enums.DbTableInfoEnum;
import com.adrninistrator.jacg.common.enums.SqlKeyEnum;
import com.adrninistrator.jacg.compatibility.CompatibilityPriorityEnum;
import com.adrninistrator.jacg.compatibility.CompatibilityRecordClassifier;
import com.adrninistrator.jacg.compatibility.CompilerProductNoiseRule;
import com.adrninistrator.jacg.compatibility.ReachabilityColumnFormatter;
import com.adrninistrator.jacg.compatibility.trace.ClassUpstreamTracer;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.conf.enums.ConfigCompatKeyEnum;
import com.adrninistrator.jacg.dto.compatibility.CompatibilityHandlerDto;
import com.adrninistrator.jacg.dto.compatibility.UpstreamTraceResult;
import com.adrninistrator.jacg.dto.method.FullMethodWithReturnType;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4JarInfo;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4MethodCall;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4MethodCatch;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4MethodInfo;
import com.adrninistrator.jacg.el.manager.ElManager;
import com.adrninistrator.jacg.handler.method.MethodInfoHandler;
import com.adrninistrator.jacg.util.JACGClassMethodUtil;
import com.adrninistrator.jacg.util.JACGSqlUtil;
import com.adrninistrator.jacg.writer.WriterSupportHeader;
import com.adrninistrator.javacg2.common.JavaCG2CommonNameConstants;
import com.adrninistrator.javacg2.common.JavaCG2Constants;
import com.adrninistrator.javacg2.common.enums.JavaCG2CallTypeEnum;
import com.adrninistrator.javacg2.common.enums.JavaCG2ConstantTypeEnum;
import com.adrninistrator.javacg2.dto.accessflag.JavaCG2AccessFlags;
import com.adrninistrator.javacg2.el.manager.JavaCG2ElManager;
import com.adrninistrator.javacg2.el.util.JavaCG2ElUtil;
import com.adrninistrator.javacg2.util.JavaCG2ClassMethodUtil;
import com.adrninistrator.javacg2.util.JavaCG2Util;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.IOException;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.function.Predicate;

/**
 * @author adrninistrator
 * @date 2025/8/1
 * @description: 检查方法调用中的调用方法处理类
 * <p>
 * 检查采用被调方驱动扫描（替代对 method_call 全表逐行扫描）：
 * 1. 按 idx_mc_hash 索引分页取去重的被调用方法hash（索引覆盖扫描，不读行）
 * 2. 每个被调用方法取一行调用点得到完整方法/返回类型/唯一类名，执行类存在性/方法存在性/门禁判定（均有缓存）
 * 3. 仅对判定可能有问题（类未找到/方法未找到/门禁通过）的方法，按 callee_method_hash 索引回查调用点行做逐点检查与记录
 * 4. 被调用类未找到的类，按 idx_mc_escn 索引回查该类全部调用点行，逐行走原行级检查逻辑（解析忽略表达式按行生效）
 * 5. 产生的记录先缓冲，最终按调用点序号排序后统一写出，保证与全表逐行扫描时的输出顺序一致
 * <p>
 * 无问题的方法（存在且门禁不通过）的调用点行完全不读取，行读取量从全表降至"去重方法数+问题方法调用点数"。
 */
public class CalleeMethodCheckHandler extends BaseCompatibilityCheckHandler {
    private static final Logger logger = LoggerFactory.getLogger(CalleeMethodCheckHandler.class);

    // 被调用类未找到结果文件（该类记录与类级检查结果重复，单独成文件便于人工查看与交叉核对）
    public static final String FILE_NAME_CLASS_NOT_FOUND = "b.1.方法调用中被调用类未找到" + JavaCG2Constants.EXT_MD;
    // 被调用类未找到 人工复核结果文件（有正向命中信号且依赖链非空）
    public static final String FILE_NAME_CLASS_NOT_FOUND_REVIEW = StringUtils.substringBeforeLast(FILE_NAME_CLASS_NOT_FOUND, JavaCG2Constants.EXT_MD) + "_人工复核" + JavaCG2Constants.EXT_MD;
    // 被调用类未找到 链空汇总结果文件（有正向命中信号但依赖链为空）
    public static final String FILE_NAME_CLASS_NOT_FOUND_EMPTY_CHAIN = StringUtils.substringBeforeLast(FILE_NAME_CLASS_NOT_FOUND, JavaCG2Constants.EXT_MD) + "_链空汇总" + JavaCG2Constants.EXT_MD;
    // 被调用类未找到 全量结果文件
    public static final String FILE_NAME_CLASS_NOT_FOUND_ALL = StringUtils.substringBeforeLast(FILE_NAME_CLASS_NOT_FOUND, JavaCG2Constants.EXT_MD) + "_全量" + JavaCG2Constants.EXT_MD;

    // 被调用方法存在问题结果文件
    public static final String FILE_NAME = "b.2.被调用方法存在问题" + JavaCG2Constants.EXT_MD;
    // 人工复核结果文件（有正向命中信号且依赖链非空）
    public static final String FILE_NAME_REVIEW = StringUtils.substringBeforeLast(FILE_NAME, JavaCG2Constants.EXT_MD) + "_人工复核" + JavaCG2Constants.EXT_MD;
    // 链空汇总结果文件（有正向命中信号但依赖链为空）
    public static final String FILE_NAME_EMPTY_CHAIN = StringUtils.substringBeforeLast(FILE_NAME, JavaCG2Constants.EXT_MD) + "_链空汇总" + JavaCG2Constants.EXT_MD;
    // 全量结果文件
    public static final String FILE_NAME_ALL = StringUtils.substringBeforeLast(FILE_NAME, JavaCG2Constants.EXT_MD) + "_全量" + JavaCG2Constants.EXT_MD;

    /*
        编译器产物结果文件（命中噪音规则的四类模式的记录降级至此，不进入b.2人工复核，保留审计痕迹）
        人工复核/链空汇总/全量，与b.1/b.2同构三文件分流
     */
    public static final String FILE_NAME_COMPILER_PRODUCT = "b.3.被调用方法为编译器产物" + JavaCG2Constants.EXT_MD;
    public static final String FILE_NAME_COMPILER_PRODUCT_REVIEW = StringUtils.substringBeforeLast(FILE_NAME_COMPILER_PRODUCT, JavaCG2Constants.EXT_MD) + "_人工复核" + JavaCG2Constants.EXT_MD;
    public static final String FILE_NAME_COMPILER_PRODUCT_EMPTY_CHAIN = StringUtils.substringBeforeLast(FILE_NAME_COMPILER_PRODUCT, JavaCG2Constants.EXT_MD) + "_链空汇总" + JavaCG2Constants.EXT_MD;
    public static final String FILE_NAME_COMPILER_PRODUCT_ALL = StringUtils.substringBeforeLast(FILE_NAME_COMPILER_PRODUCT, JavaCG2Constants.EXT_MD) + "_全量" + JavaCG2Constants.EXT_MD;
    public static final String[] FILE_HEADER_ARRAY = new String[]{
            "问题描述",
            "调用方法",
            "调用方法返回类型",
            "调用类名",
            "调用方法代码行号",
            "方法调用类型",
            "调用类所在jar文件路径",
            "调用类所在jar文件内部路径",
            "被调用方法",
            "被调用方法返回类型",
            "被调用类名",
            "被调用方法所在jar文件路径",
            "被调用方法所在jar文件内部路径",
            "类级引用链（非调用链，最顶层项目类>…>直接引用方>被引用的类）",
            "优先级",
            // 向上调用链入口类是否满足要求（如包含关键字），用于确认缺失的方法是否会被调用到
            "入口类满足要求",
            // 方法级调用点可达性：从直接调用方沿 method_call 向上追溯，判断是否到达项目类（应用jar）
            "调用点可达性(自动)",
            // 可达性终点/路径证据（与 query_call_chain 同口径）
            "终点类型",
            "终点方法",
            "终点依据",
            "路径深度",
            "路径"
    };
    public static final String FILE_HEADER = StringUtils.join(FILE_HEADER_ARRAY, JavaCG2Constants.FLAG_TAB);

    // 被调用类未找到的问题描述（该类记录写入单独的结果文件）
    public static final String REASON_CALLEE_CLASS_NOT_FOUND = "方法调用中的被调用类未找到";

    // 未找到被调用方法的问题描述
    public static final String REASON_CALLEE_METHOD_NOT_FOUND = "未找到被调用方法";

    /*
        编译器产物噪音规则命中的问题描述（四类，命中时记录降级到b.3，不进入b.2人工复核）
        真实信号边界在checkCompilerProductNoise()中保证
     */
    public static final String REASON_PROXY_GENERATED_CLASS = "被调用方法为动态代理生成类方法（类名含$$，运行时生成，静态解析天然不可见）";
    public static final String REASON_COMPILER_SYNTHETIC_METHOD = "被调用方法为编译器合成方法（access$/lambda$前缀，跨版本重编译后形态变化属预期）";
    public static final String REASON_ENUM_SYNTHETIC_METHOD = "被调用方法为枚举编译器合成方法（values/valueOf），类存在且仍为枚举，疑似签名匹配差异";
    public static final String REASON_BRIDGE_SIGNATURE_DIFF = "被调用方法疑似桥接方法签名差异（同类存在同名方法，泛型擦除导致精确匹配失败）";
    private static final Set<String> COMPILER_PRODUCT_NOISE_REASON_SET = new HashSet<>(Arrays.asList(
            REASON_PROXY_GENERATED_CLASS,
            REASON_COMPILER_SYNTHETIC_METHOD,
            REASON_ENUM_SYNTHETIC_METHOD,
            REASON_BRIDGE_SIGNATURE_DIFF
    ));

    /*
        catch守护判定使用的异常类型（仅"找不到类"相关的异常）
        不包含java.lang.Exception/Throwable等通用异常——通用异常处理通常不是专门针对找不到类的检测，标注为守护会造成误导
        java.lang.ClassNotFoundException: Class.forName等显式加载找不到类
        java.lang.NoClassDefFoundError: 编译时存在、运行时缺失/初始化失败
        java.lang.LinkageError: NoClassDefFoundError的父类（catch LinkageError同样覆盖运行时缺类）
     */
    private static final List<String> CATCH_GUARD_EXCEPTION_TYPE_LIST = Arrays.asList(
            "java.lang.ClassNotFoundException",
            "java.lang.NoClassDefFoundError",
            "java.lang.LinkageError"
    );

    /*
        签名多态类（调用点记录的是调用处的静态类型签名，字节码中为擦除后的签名，按完整方法精确匹配无法查到，
        且为JDK内部固定机制，不存在有意义的版本间方法缺失，跳过方法存在性判定）
     */
    private static final Set<String> SIGNATURE_POLYMORPHIC_CLASS_NAME_SET = new HashSet<>(Arrays.asList(
            "java.lang.invoke.VarHandle",
            "java.lang.invoke.MethodHandle"
    ));

    /*
        记录缓冲上限（超过后冲刷当前缓冲并记录警告——问题记录数极大时输出顺序可能与全表逐行扫描不一致，记录内容不变）
     */
    private static final int MAX_PENDING_RECORD_NUM = 1000_000;

    // 被调用类未找到结果文件的Writer（人工复核/链空汇总/全量，按序）
    private WriterSupportHeader classNotFoundReviewWriter;
    private WriterSupportHeader classNotFoundEmptyChainWriter;
    private WriterSupportHeader classNotFoundFullWriter;

    // 被调用方法存在问题结果文件的Writer（人工复核/链空汇总/全量，按序）
    private WriterSupportHeader reviewWriter;
    private WriterSupportHeader emptyChainWriter;
    private WriterSupportHeader fullWriter;

    // 编译器产物结果文件的Writer（人工复核/链空汇总/全量，按序）
    private WriterSupportHeader compilerProductReviewWriter;
    private WriterSupportHeader compilerProductEmptyChainWriter;
    private WriterSupportHeader compilerProductFullWriter;

    // 编译器产物噪音规则开关（compat.noise.rule，默认true；关闭时行为与旧版一致）
    private boolean compilerProductNoiseRuleEnabled;

    // 是否检查调用方相关问题（可见性/static）；关闭时只输出类/方法未找到（主要检查）
    private boolean callerIssueCheckEnabled;

    /*
        编译器产物噪音规则判定结果缓存（按被调用完整方法，同一方法判定固定）
        value: 命中的噪音问题描述；未命中时为null
     */
    private final Map<String, String> compilerProductNoiseReasonCache = new HashMap<>();

    // javacg2的EL管理器（使用解析忽略表达式判断被调用方法是否被解析侧跳过）
    private JavaCG2ElManager javaCG2ElManager;

    // 兼容性检查忽略EL管理器（与类级检查使用同一忽略表达式，er=调用类，ee=被调用类）
    private ElManager elManager;

    // 兼容性检查记录分类器
    private CompatibilityRecordClassifier classifier;

    // 类向上追溯器（生成项目类依赖链）
    private ClassUpstreamTracer upstreamTracer;

    // 方法级调用点可达性缓存（callerMethodHash → 判定文本）
    private final Map<String, String> methodReachabilityCache = new HashMap<>();

    // b.2 终点/路径列生成器（懒初始化，仅完整主库检查模式使用）
    private DbReachabilityColumnGenerator reachabilityColumnGenerator;

    private DbReachabilityColumnGenerator getReachabilityColumnGenerator() {
        if (reachabilityColumnGenerator == null) {
            reachabilityColumnGenerator = new DbReachabilityColumnGenerator(dbOperWrapper, configureWrapper);
        }
        return reachabilityColumnGenerator;
    }

    /*
        被调用方法存在性查询结果缓存
        key: 被调用完整方法+返回类型
        value: 查询到的方法信息；未查询到时为 METHOD_INFO_NOT_EXISTS 占位对象
        （同一被调方法被大量重复调用，存在性查询结果固定，缓存后避免重复查库及父类遍历）
     */
    private final Map<String, WriteDbData4MethodInfo> calleeMethodExistsCache = new HashMap<>();

    // 被调用方法不存在的缓存占位对象
    private static final WriteDbData4MethodInfo METHOD_INFO_NOT_EXISTS = new WriteDbData4MethodInfo();

    /*
        被调用方法命中解析忽略表达式的判定结果缓存（同一被调用方法的判定结果固定，避免对每个调用点重复执行表达式）
     */
    private final Map<String, Boolean> calleeMethodParseIgnoredCache = new HashMap<>();

    /*
        调用方相关问题门禁结果缓存（被调用方法是否可能出现调用方相关问题）
        key: 被调用方法HASH+长度
        value: true: 可能有问题需要逐点检查 false: 无风险跳过
     */
    private final Map<String, Boolean> callerIssueGateCache = new HashMap<>();

    /*
        调用方方法的catch守护信息缓存（仅"找不到类"相关异常的catch）
        key: 调用方方法HASH+长度
        value: 该方法中catch守护的try代码块列表（空列表代表无守护信息，如精简库无method_catch数据）
     */
    private final Map<String, List<WriteDbData4MethodCatch>> callerCatchGuardCache = new HashMap<>();

    /*
        被调用类未找到的唯一类名集合（被调方驱动扫描发现后，按类回查调用点行做行级检查）
     */
    private final Set<String> missingCalleeSimpleClassNameSet = new HashSet<>();

    /*
        待写出的检查记录缓冲（被调方驱动扫描产生的记录先缓冲，最终按调用点序号排序写出，保证与全表逐行扫描时输出顺序一致）
     */
    private final List<PendingRecord> pendingRecordList = new ArrayList<>();

    /*
        候选预筛（compat.candidate.prefilter=true 时由 RunnerJarCompatibilityCheck 传入）
        为null时执行全量检查；非null时跳过“可证明不会产生记录”的被调用方法（public 且 static 一致且精确存在）
     */
    private Predicate<String> skipCalleeMethodHashPredicate;

    // 分段耗时统计（用于评估按问题类型拆分检查的成本）
    private int methodNotFoundHashNum;
    private int gatePassedHashNum;
    private int gatedCallRowNum;
    private int missingClassRowNum;
    private int skippedCompiledProjectCallRowNum;

    public CalleeMethodCheckHandler(ConfigureWrapper configureWrapper) {
        super(configureWrapper);
    }

    // 检查方法调用中的被调用方法（被调方驱动扫描，结果按调用点序号排序后由传入的Writer分流写出）
    public boolean check() {
        // 读取编译器产物噪音规则开关（默认true，关闭时行为与旧版一致）
        compilerProductNoiseRuleEnabled = configureWrapper.getMainConfig(ConfigCompatKeyEnum.CKE_COMPAT_NOISE_RULE);
        // 读取调用方相关问题检查开关（默认true；关闭时只做类/方法存在性检查）
        callerIssueCheckEnabled = configureWrapper.getMainConfig(ConfigCompatKeyEnum.CKE_COMPAT_CHECK_CALLER_ISSUE);
        try {
            long stage1StartTime = System.currentTimeMillis();
            if (!driveByCalleeMethodHash()) {
                return false;
            }
            long stage1Cost = System.currentTimeMillis() - stage1StartTime;
            long stage2StartTime = System.currentTimeMillis();
            if (!driveByMissingCalleeClass()) {
                return false;
            }
            long stage2Cost = System.currentTimeMillis() - stage2StartTime;
            logger.info("方法调用检查耗时 阶段1(类/方法存在性+门禁+方法问题行回查)={}ms 阶段2(被调用类未找到行回查)={}ms 统计: 方法未找到hash={} 门禁命中hash={} 门禁行={} 缺失类={} 阶段2行={}",
                    stage1Cost, stage2Cost, methodNotFoundHashNum, gatePassedHashNum, gatedCallRowNum,
                    missingCalleeSimpleClassNameSet.size(), missingClassRowNum, skippedCompiledProjectCallRowNum);
            long flushStartTime = System.currentTimeMillis();
            flushPendingRecords();
            logger.info("方法调用检查耗时 写出结果={}ms", System.currentTimeMillis() - flushStartTime);
        } catch (Exception e) {
            logger.error("error ", e);
            return false;
        }
        return true;
    }

    /**
     * 被调方驱动扫描第一阶段：按去重的被调用方法hash逐方法判定
     * 每个方法取一行调用点得到完整方法/原始返回类型/唯一类名，执行类存在性/方法存在性/门禁判定（均有缓存）；
     * 仅对判定可能有问题（方法未找到/门禁通过）的方法回查调用点行做逐点检查与记录；
     * 被调用类未找到的方法跳过（记录类名，由第二阶段按类回查行处理）
     *
     * @return
     */
    private boolean driveByCalleeMethodHash() throws IOException {
        int distinctHashNum = 0;
        String lastCalleeMethodHash = "";
        while (true) {
            List<String> calleeMethodHashList = queryDistinctCalleeMethodHash(lastCalleeMethodHash);
            if (JavaCG2Util.isCollectionEmpty(calleeMethodHashList)) {
                break;
            }
            for (String calleeMethodHash : calleeMethodHashList) {
                lastCalleeMethodHash = calleeMethodHash;
                if (skipCalleeMethodHashPredicate != null && skipCalleeMethodHashPredicate.test(calleeMethodHash)) {
                    // 候选预筛：可证明不会产生记录的方法直接跳过，不执行逐方法判定与行回查
                    continue;
                }
                distinctHashNum++;
                handleOneCalleeMethod(calleeMethodHash);
            }
            if (calleeMethodHashList.size() < JACGConstants.DB_PAGE_HANDLE_SIZE) {
                break;
            }
        }
        logger.info("被调方驱动扫描：去重被调用方法数 {}", distinctHashNum);
        return true;
    }

    // 分页查询去重的被调用方法hash（走 callee_method_hash 索引的覆盖扫描）
    private List<String> queryDistinctCalleeMethodHash(String lastCalleeMethodHash) {
        boolean firstQuery = StringUtils.isEmpty(lastCalleeMethodHash);
        SqlKeyEnum sqlKeyEnum = firstQuery ? SqlKeyEnum.MC_QUERY_DISTINCT_CALLEE_HASH_FIRST : SqlKeyEnum.MC_QUERY_DISTINCT_CALLEE_HASH_BY_PAGE;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select distinct " + DC.MC_CALLEE_METHOD_HASH + " from " + DbTableInfoEnum.DTIE_METHOD_CALL.getTableName();
            if (!firstQuery) {
                sql += " where " + DC.MC_CALLEE_METHOD_HASH + " > ?";
            }
            sql += " order by " + DC.MC_CALLEE_METHOD_HASH + " limit ?";
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }
        List<Object> argList = new ArrayList<>();
        if (!firstQuery) {
            argList.add(lastCalleeMethodHash);
        }
        argList.add(JACGConstants.DB_PAGE_HANDLE_SIZE);
        return dbOperator.queryListOneColumn(sql, String.class, argList.toArray());
    }

    // 处理一个被调用方法（取一行调用点判定后按需回查调用点）
    private void handleOneCalleeMethod(String calleeMethodHash) throws IOException {
        // 取该方法一行调用点，得到完整方法/原始返回类型/唯一类名
        WriteDbData4MethodCall methodCall = queryOneRowByCalleeMethodHash(calleeMethodHash);
        if (methodCall == null) {
            return;
        }
        String calleeFullMethod = methodCall.getCalleeFullMethod();
        String calleeClassName = JavaCG2ClassMethodUtil.getClassNameFromMethod(calleeFullMethod);
        if (JavaCG2ConstantTypeEnum.getFromType(calleeClassName).isPrimitive()) {
            // 被调用类为基本类型，跳过以下检查
            return;
        }

        // 被调用类为签名多态类时跳过（调用点记录的静态类型签名与字节码擦除后的签名不一致，无法按完整方法匹配，且不存在有意义的方法缺失）
        if (SIGNATURE_POLYMORPHIC_CLASS_NAME_SET.contains(calleeClassName)) {
            return;
        }

        // 被调用方法命中解析忽略表达式时跳过（解析侧不会将这些方法写入任何库的method_info，无法判定存在性，默认表达式即hashCode()/equals(java.lang.Object)）
        if (checkCalleeMethodParseIgnored(calleeFullMethod)) {
            return;
        }

        // 检查被调用类是否存在（结果按类名缓存）
        if (!checkClassExists(calleeClassName)) {
            // 被调用类未找到：记录类的唯一类名，由第二阶段按类回查调用点行做行级检查（解析忽略表达式按行生效）
            missingCalleeSimpleClassNameSet.add(methodCall.getCalleeSimpleClassName());
            return;
        }

        // 检查被调用方法是否存在（带缓存）
        WriteDbData4MethodInfo methodInfo = checkCalleeMethodExists(calleeFullMethod, methodCall.getRawReturnType());
        if (methodInfo == null) {
            methodNotFoundHashNum++;
            /*
                未找到被调用方法：先判定编译器产物噪音规则（四类模式，带缓存）
                命中时记录降级到b.3（不进入b.2人工复核，保留审计痕迹）；未命中走原b.2路径
             */
            String recordReason = compilerProductNoiseRuleEnabled ? checkCompilerProductNoise(calleeFullMethod, calleeClassName) : null;
            if (recordReason == null) {
                recordReason = REASON_CALLEE_METHOD_NOT_FOUND;
            }
            // 回查该方法的全部调用点，逐条记录
            handleCallSitesByCalleeMethodHash(calleeMethodHash, recordReason, methodInfo);
            return;
        }
        // 门禁判断（带缓存）：被调用方法是否可能出现调用方相关问题（非public修饰符/static不一致），无风险则跳过逐点检查
        if (!checkMayHaveCallerIssue(calleeMethodHash, methodInfo)) {
            // 无调用方相关问题的方法：调用点行完全不读取
            return;
        }
        gatePassedHashNum++;
        // 检查存在的方法：回查该方法的全部调用点，逐点检查
        handleCallSitesByCalleeMethodHash(calleeMethodHash, null, methodInfo);
    }

    // 按被调用方法hash取一行调用点（得到完整方法/原始返回类型/唯一类名）
    private WriteDbData4MethodCall queryOneRowByCalleeMethodHash(String calleeMethodHash) {
        SqlKeyEnum sqlKeyEnum = SqlKeyEnum.MC_QUERY_ONE_ROW_BY_CALLEE_HASH;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select " + JACGSqlUtil.getTableAllColumns(DbTableInfoEnum.DTIE_METHOD_CALL) +
                    " from " + DbTableInfoEnum.DTIE_METHOD_CALL.getTableName() +
                    " where " + DC.MC_CALLEE_METHOD_HASH + " = ? limit 1";
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }
        List<WriteDbData4MethodCall> methodCallList = dbOperator.queryList(sql, WriteDbData4MethodCall.class, calleeMethodHash);
        return JavaCG2Util.isCollectionEmpty(methodCallList) ? null : methodCallList.get(0);
    }

    /**
     * 回查被调用方法的全部调用点并逐条处理
     *
     * @param calleeMethodHash  被调用方法HASH+长度
     * @param recordReason      非null时对每个调用点记录问题（方法未找到）；null时对每个调用点做存在的方法的逐点检查
     * @param methodInfo        被调用方法信息（recordReason为null时非null）
     */
    private void handleCallSitesByCalleeMethodHash(String calleeMethodHash, String recordReason, WriteDbData4MethodInfo methodInfo) throws IOException {
        List<String> existsInstructionList = JavaCG2CallTypeEnum.getExistsInstructionList();
        int startCallId = 0;
        while (true) {
            SqlKeyEnum sqlKeyEnum = SqlKeyEnum.MC_QUERY_CALL_SITES_BY_HASH_PAGE;
            String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
            if (sql == null) {
                sql = "select " + JACGSqlUtil.getTableAllColumns(DbTableInfoEnum.DTIE_METHOD_CALL) +
                        " from " + DbTableInfoEnum.DTIE_METHOD_CALL.getTableName() +
                        " where " + DC.MC_CALLEE_METHOD_HASH + " = ?" +
                        " and " + DC.MC_CALL_ID + " > ?" +
                        " and " + DC.MC_CALL_TYPE + " in " + JACGSqlUtil.genQuestionString(existsInstructionList.size()) +
                        " order by " + DC.MC_CALL_ID + " limit ?";
                sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
            }
            List<Object> argList = new ArrayList<>();
            argList.add(calleeMethodHash);
            argList.add(startCallId);
            argList.addAll(existsInstructionList);
            argList.add(JACGConstants.DB_PAGE_HANDLE_SIZE);
            List<WriteDbData4MethodCall> callSiteList = dbOperator.queryList(sql, WriteDbData4MethodCall.class, argList.toArray());
            if (JavaCG2Util.isCollectionEmpty(callSiteList)) {
                break;
            }
            if (recordReason == null) {
                gatedCallRowNum += callSiteList.size();
            }
            for (WriteDbData4MethodCall callSite : callSiteList) {
                // 调用方属于“本次会重新编译的项目类”时跳过
                if (isSkipCompiledProjectCaller(callSite)) {
                    skippedCompiledProjectCallRowNum++;
                    continue;
                }
                if (recordReason != null) {
                    // 记录存在问题的被调用方法
                    recordErrorCalleeMethod(callSite, recordReason);
                } else {
                    // 检查存在的方法
                    checkExistedMethod(callSite, methodInfo);
                }
            }
            startCallId = callSiteList.get(callSiteList.size() - 1).getCallId();
            if (callSiteList.size() < JACGConstants.DB_PAGE_HANDLE_SIZE) {
                break;
            }
        }
    }

    /**
     * 被调方驱动扫描第二阶段：对被调用类未找到的类，按唯一类名回查该类全部调用点行，逐行走原行级检查逻辑
     * 行级逻辑与全表逐行扫描时一致：解析忽略表达式按行生效（命中跳过），被调用类未找到记录问题
     *
     * @return
     */
    private boolean driveByMissingCalleeClass() throws IOException {
        if (missingCalleeSimpleClassNameSet.isEmpty()) {
            return true;
        }
        List<String> existsInstructionList = JavaCG2CallTypeEnum.getExistsInstructionList();
        int missingCalleeClassNum = missingCalleeSimpleClassNameSet.size();
        int processedNum = 0;
        for (String calleeSimpleClassName : missingCalleeSimpleClassNameSet) {
            processedNum++;
            if (processedNum % 100 == 0) {
                logger.info("被调用类未找到的行回查进度 {}/{}", processedNum, missingCalleeClassNum);
            }
            int startCallId = 0;
            while (true) {
                SqlKeyEnum sqlKeyEnum = SqlKeyEnum.MC_QUERY_ROWS_BY_CALLEE_SCN_PAGE;
                String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
                if (sql == null) {
                    sql = "select " + JACGSqlUtil.getTableAllColumns(DbTableInfoEnum.DTIE_METHOD_CALL) +
                            " from " + DbTableInfoEnum.DTIE_METHOD_CALL.getTableName() +
                            " where " + DC.MC_CALLEE_SIMPLE_CLASS_NAME + " = ?" +
                            " and " + DC.MC_CALL_ID + " > ?" +
                            " and " + DC.MC_CALL_TYPE + " in " + JACGSqlUtil.genQuestionString(existsInstructionList.size()) +
                            " order by " + DC.MC_CALL_ID + " limit ?";
                    sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
                }
                List<Object> argList = new ArrayList<>();
                argList.add(calleeSimpleClassName);
                argList.add(startCallId);
                argList.addAll(existsInstructionList);
                argList.add(JACGConstants.DB_PAGE_HANDLE_SIZE);
                List<WriteDbData4MethodCall> methodCallList = dbOperator.queryList(sql, WriteDbData4MethodCall.class, argList.toArray());
                if (JavaCG2Util.isCollectionEmpty(methodCallList)) {
                    break;
                }
                missingClassRowNum += methodCallList.size();
                for (WriteDbData4MethodCall methodCall : methodCallList) {
                    // 调用方属于“本次会重新编译的项目类”时跳过
                    if (isSkipCompiledProjectCaller(methodCall)) {
                        skippedCompiledProjectCallRowNum++;
                        continue;
                    }
                    // 处理一个方法调用（行级原逻辑：基本类型/签名多态/解析忽略跳过，被调用类未找到记录问题）
                    handleOneMethodCall(methodCall);
                }
                startCallId = methodCallList.get(methodCallList.size() - 1).getCallId();
                if (methodCallList.size() < JACGConstants.DB_PAGE_HANDLE_SIZE) {
                    break;
                }
            }
        }
        return true;
    }

    // 判断存在的方法是否可能出现调用方相关问题
    private boolean mayHaveCallerIssue(WriteDbData4MethodInfo methodInfo, String calleeMethodHash) {
        JavaCG2AccessFlags methodAccessFlags = new JavaCG2AccessFlags(methodInfo.getAccessFlags());
        if (!methodAccessFlags.isPublic()) {
            // 非public方法（private/protected/default）与调用方有关，需要逐点检查
            return true;
        }
        // public方法：检查是否存在static一致性问题（静态方法与调用类型的不匹配与调用点call_type有关）
        return existsStaticMismatch(calleeMethodHash, methodAccessFlags.isStatic());
    }

    // 判断是否存在static一致性问题（静态方法与调用点的调用类型不匹配；idx_mc_hash含call_type列时为索引覆盖查询）
    private boolean existsStaticMismatch(String calleeMethodHash, boolean isStatic) {
        SqlKeyEnum sqlKeyEnum = isStatic ? SqlKeyEnum.MC_COUNT_NON_STATIC_MISMATCH : SqlKeyEnum.MC_COUNT_STATIC_MISMATCH;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select count(*) from " + DbTableInfoEnum.DTIE_METHOD_CALL.getTableName() +
                    " where " + DC.MC_CALLEE_METHOD_HASH + " = ? and " + DC.MC_CALL_TYPE;
            if (isStatic) {
                // 被调用方法是静态方法，检查是否存在非静态调用
                sql += " <> ?";
            } else {
                // 被调用方法是非静态方法，检查是否存在静态调用
                sql += " = ?";
            }
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }
        Integer count = dbOperator.queryObjectOneColumn(sql, Integer.class, calleeMethodHash,
                JavaCG2CallTypeEnum.CTE_RAW_INVOKE_STATIC.getType());
        return count != null && count > 0;
    }

    // 处理一个被调用类（行级原逻辑，被调用类未找到的行回查时使用）
    private void handleOneMethodCall(WriteDbData4MethodCall methodCall) throws IOException {
        // 调用方属于“本次会重新编译的项目类”时跳过该调用行
        if (isSkipCompiledProjectCaller(methodCall)) {
            return;
        }
        String calleeClassName = JavaCG2ClassMethodUtil.getClassNameFromMethod(methodCall.getCalleeFullMethod());
        if (JavaCG2ConstantTypeEnum.getFromType(calleeClassName).isPrimitive()) {
            // 被调用类为基本类型，跳过以下检查
            return;
        }

        // 被调用类为签名多态类时跳过
        if (SIGNATURE_POLYMORPHIC_CLASS_NAME_SET.contains(calleeClassName)) {
            return;
        }

        // 被调用方法命中解析忽略表达式时跳过
        if (checkCalleeMethodParseIgnored(methodCall.getCalleeFullMethod())) {
            return;
        }

        // 检查该行的被调用类是否存在（唯一类名可能对应多个完整类名——同名类歧义，按行内完整类名判定，不能假设驱动阶段判定的类缺失适用于全部行）
        if (checkClassExists(calleeClassName)) {
            return;
        }

        /*
            被调用类未找到，记录存在问题的被调用方法
            动态代理生成类（类名含$$）在静态解析库中天然不存在（运行时生成），命中噪音规则时降级到b.3
         */
        String reason = (compilerProductNoiseRuleEnabled && CompilerProductNoiseRule.isProxyGeneratedClassName(calleeClassName))
                ? REASON_PROXY_GENERATED_CLASS : REASON_CALLEE_CLASS_NOT_FOUND;
        recordErrorCalleeMethod(methodCall, reason);
    }

    // 判断被调用方法是否命中解析忽略表达式（结果按被调用方法缓存；未设置EL管理器时视为未命中）
    private boolean checkCalleeMethodParseIgnored(String calleeFullMethod) {
        if (javaCG2ElManager == null) {
            return false;
        }
        Boolean cachedResult = calleeMethodParseIgnoredCache.get(calleeFullMethod);
        if (cachedResult != null) {
            return cachedResult;
        }
        // 检测用途执行表达式，不写解析忽略数据的日志文件（这里的判定不对应解析侧跳过数据）
        JavaCG2ElUtil.setRunInCheckerFlag();
        boolean result;
        try {
            result = javaCG2ElManager.checkIgnoreParseMethod(calleeFullMethod);
        } finally {
            JavaCG2ElUtil.clearRunInCheckerFlag();
        }
        calleeMethodParseIgnoredCache.put(calleeFullMethod, result);
        return result;
    }

    // 判断存在的方法是否可能出现调用方相关问题（结果按被调用方法缓存）
    private boolean checkMayHaveCallerIssue(String calleeMethodHash, WriteDbData4MethodInfo methodInfo) {
        if (!callerIssueCheckEnabled) {
            // 关闭调用方相关问题检查：存在的 public/非 public 方法都不回查调用点
            return false;
        }
        Boolean cachedResult = callerIssueGateCache.get(calleeMethodHash);
        if (cachedResult != null) {
            return cachedResult;
        }
        boolean result = mayHaveCallerIssue(methodInfo, calleeMethodHash);
        callerIssueGateCache.put(calleeMethodHash, result);
        return result;
    }

    /**
     * 检查被调用方法是否存在
     *
     * @param calleeFullMethod 被调用完整方法
     * @param rawReturnType    被调用方法原始返回类型
     * @return
     */
    private WriteDbData4MethodInfo checkCalleeMethodExists(String calleeFullMethod, String rawReturnType) {
        // 先查存在性缓存（同一被调方法的查询结果固定）
        String methodKey = calleeFullMethod + JACGConstants.FLAG_SPACE + rawReturnType;
        WriteDbData4MethodInfo cachedMethodInfo = calleeMethodExistsCache.get(methodKey);
        if (cachedMethodInfo != null) {
            return (cachedMethodInfo == METHOD_INFO_NOT_EXISTS) ? null : cachedMethodInfo;
        }
        WriteDbData4MethodInfo methodInfo = queryCalleeMethodExists(calleeFullMethod, rawReturnType);
        calleeMethodExistsCache.put(methodKey, methodInfo == null ? METHOD_INFO_NOT_EXISTS : methodInfo);
        return methodInfo;
    }

    // 查询被调用方法是否存在（从当前类到父类/接口开始尝试）
    private WriteDbData4MethodInfo queryCalleeMethodExists(String calleeFullMethod, String rawReturnType) {
        String methodNameAndArgTypes = JACGClassMethodUtil.getMethodNameWithArgsFromFull(calleeFullMethod);
        List<FullMethodWithReturnType> fullMethodWithReturnTypeList = new ArrayList<>();
        // 从当前类到父类/接口开始尝试，判断对应方法是否存在
        fullMethodWithReturnTypeList.add(new FullMethodWithReturnType(calleeFullMethod, rawReturnType));
        String calleeClassName = JavaCG2ClassMethodUtil.getClassNameFromMethod(calleeFullMethod);
        if (!JavaCG2CommonNameConstants.CLASS_NAME_OBJECT.equals(calleeClassName)) {
            // 当被调用类不是Object时，添加Object类对应方法
            String objectMethod = JavaCG2ClassMethodUtil.formatFullMethodWithArgTypes(JavaCG2CommonNameConstants.CLASS_NAME_OBJECT, methodNameAndArgTypes);
            fullMethodWithReturnTypeList.add(new FullMethodWithReturnType(objectMethod, rawReturnType));
        }

        for (CompatibilityHandlerDto compatibilityHandlerDto : compatibilityHandlerDtoList) {
            MethodInfoHandler tmpMethodInfoHandler = compatibilityHandlerDto.getMethodInfoHandler();
            List<String> superClassNameList = new ArrayList<>();
            for (FullMethodWithReturnType fullMethodWithReturnType : fullMethodWithReturnTypeList) {
                // 根据完整方法查询方法信息，若在当前类中未查找到，则在父类与接口中查找
                WriteDbData4MethodInfo methodInfo = tmpMethodInfoHandler.queryMethodByFullMethodSuperInterface(fullMethodWithReturnType.getFullMethod(),
                        fullMethodWithReturnType.getReturnType(), superClassNameList);
                if (methodInfo != null) {
                    return methodInfo;
                }
            }
            // 添加父类/接口相关方法
            for (String superClassName : superClassNameList) {
                String superMethod = JavaCG2ClassMethodUtil.formatFullMethodWithArgTypes(superClassName, methodNameAndArgTypes);
                FullMethodWithReturnType superFullMethodWithReturnType = new FullMethodWithReturnType(superMethod, rawReturnType);
                if (!fullMethodWithReturnTypeList.contains(superFullMethodWithReturnType)) {
                    fullMethodWithReturnTypeList.add(superFullMethodWithReturnType);
                }
            }
        }
        return null;
    }

    // 判断问题描述是否命中编译器产物噪音规则（前缀匹配——桥接签名差异的原因会追加同类同名方法明细后缀）
    private boolean isCompilerProductNoiseReason(String reason) {
        for (String noiseReason : COMPILER_PRODUCT_NOISE_REASON_SET) {
            if (reason.startsWith(noiseReason)) {
                return true;
            }
        }
        return false;
    }

    /*
        判定未找到的被调用方法是否命中编译器产物噪音规则（结果按被调用完整方法缓存）
        规则命中返回对应的噪音问题描述（记录降级到b.3）；未命中返回null（走原b.2路径）

        规则与真实信号边界：
        1. 动态代理生成类（类名含$$）——运行时生成，静态解析天然不可见，无真实信号可能
        2. 编译器合成方法（access$/lambda$前缀）——项目代码不应对其有语义依赖
        3. 枚举合成方法（values/valueOf）——仅当类存在且仍为枚举时降级；类不再是枚举为真实信号，保留b.2
        4. 桥接签名差异——仅当同类存在同名方法时降级（泛型擦除导致精确匹配失败）；同名方法也不存在为真实信号，保留b.2
     */
    private String checkCompilerProductNoise(String calleeFullMethod, String calleeClassName) {
        String cachedReason = compilerProductNoiseReasonCache.get(calleeFullMethod);
        if (cachedReason != null || compilerProductNoiseReasonCache.containsKey(calleeFullMethod)) {
            return cachedReason;
        }

        String noiseReason = null;
        // 规则3：动态代理生成类
        if (CompilerProductNoiseRule.isProxyGeneratedClassName(calleeClassName)) {
            noiseReason = REASON_PROXY_GENERATED_CLASS;
        }
        if (noiseReason == null) {
            String calleeMethodName = JavaCG2ClassMethodUtil.getMethodNameFromFull(calleeFullMethod);
            // 规则2：编译器合成方法（access$/lambda$）
            if (CompilerProductNoiseRule.isCompilerSyntheticMethodName(calleeMethodName)) {
                noiseReason = REASON_COMPILER_SYNTHETIC_METHOD;
            }
            // 规则1：枚举合成方法（类存在且仍为枚举）
            if (noiseReason == null && CompilerProductNoiseRule.isEnumSyntheticMethodName(calleeMethodName)
                    && checkExtendsImplClass(java.lang.Enum.class.getName(), calleeClassName)) {
                noiseReason = REASON_ENUM_SYNTHETIC_METHOD;
            }
            // 规则4：桥接签名差异（同类存在同名方法，附带展示同类同名方法签名明细，便于人工区分签名变更与泛型擦除差异）
            if (noiseReason == null) {
                String sameNameMethodDetail = genSameNameMethodDetail(calleeClassName, calleeMethodName);
                if (sameNameMethodDetail != null) {
                    noiseReason = REASON_BRIDGE_SIGNATURE_DIFF + "，同类同名方法: " + sameNameMethodDetail;
                }
            }
        }

        compilerProductNoiseReasonCache.put(calleeFullMethod, noiseReason);
        if (noiseReason != null) {
            logger.info("被调用方法命中编译器产物噪音规则，记录降级到b.3: {} {}", calleeFullMethod, noiseReason);
        }
        return noiseReason;
    }

    /*
        生成同类同名方法签名明细（桥接签名差异降级时附带展示，跨主库与各环境库判定）
        格式: 完整方法:返回类型，多个以、分隔；不存在同名方法时返回null
     */
    private String genSameNameMethodDetail(String className, String methodName) {
        for (CompatibilityHandlerDto compatibilityHandlerDto : compatibilityHandlerDtoList) {
            MethodInfoHandler tmpMethodInfoHandler = compatibilityHandlerDto.getMethodInfoHandler();
            List<FullMethodWithReturnType> fullMethodWithReturnTypeList = tmpMethodInfoHandler.queryMethodByClassMethod(className, methodName);
            if (JavaCG2Util.isCollectionEmpty(fullMethodWithReturnTypeList)) {
                continue;
            }
            StringBuilder stringBuilder = new StringBuilder();
            for (FullMethodWithReturnType fullMethodWithReturnType : fullMethodWithReturnTypeList) {
                if (stringBuilder.length() > 0) {
                    stringBuilder.append("、");
                }
                stringBuilder.append(fullMethodWithReturnType.getFullMethod()).append(":").append(fullMethodWithReturnType.getReturnType());
            }
            return stringBuilder.toString();
        }
        return null;
    }

    /*
        为问题记录生成catch守护标注（仅"找不到类"相关异常：ClassNotFoundException/NoClassDefFoundError/LinkageError）
        判定：调用点(call_id)落在调用方方法中catch以上异常的try代码块区间[try_min_call_id, try_max_call_id]内
        守护信息按调用方方法HASH缓存（同一方法的catch信息固定）；精简库无method_catch数据时返回null（不标注）
        仅标注不降级——守护代码的正确性仍由人工终审
     */
    private String genCatchGuardAnnotation(WriteDbData4MethodCall methodCall) {
        List<WriteDbData4MethodCatch> catchGuardList = callerCatchGuardCache.computeIfAbsent(methodCall.getCallerMethodHash(), this::queryCatchGuardInfo);
        if (JavaCG2Util.isCollectionEmpty(catchGuardList)) {
            return null;
        }
        int callId = methodCall.getCallId();
        for (WriteDbData4MethodCatch catchGuard : catchGuardList) {
            if (callId >= catchGuard.getTryMinCallId() && callId <= catchGuard.getTryMaxCallId()) {
                return ";调用点位于catch " + catchGuard.getCatchExceptionType() + "的try块内(源码第" + catchGuard.getTryStartLineNumber()
                        + "-" + catchGuard.getTryEndLineNumber() + "行),疑似被守护";
            }
        }
        return null;
    }

    // 查询调用方方法中catch"找不到类"相关异常的try代码块信息（走method_hash索引）
    private List<WriteDbData4MethodCatch> queryCatchGuardInfo(String callerMethodHash) {
        SqlKeyEnum sqlKeyEnum = SqlKeyEnum.MCTH_QUERY_CATCH_GUARD_BY_CALLER;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select " + JACGSqlUtil.joinColumns(
                    DC.MCTH_CATCH_EXCEPTION_TYPE,
                    DC.MCTH_TRY_MIN_CALL_ID,
                    DC.MCTH_TRY_MAX_CALL_ID,
                    DC.MCTH_TRY_START_LINE_NUMBER,
                    DC.MCTH_TRY_END_LINE_NUMBER) +
                    " from " + DbTableInfoEnum.DTIE_METHOD_CATCH.getTableName() +
                    " where " + DC.MCTH_METHOD_HASH + " = ?" +
                    " and " + DC.MCTH_CATCH_EXCEPTION_TYPE + " in " + JACGSqlUtil.genQuestionString(CATCH_GUARD_EXCEPTION_TYPE_LIST.size());
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }
        List<Object> argList = new ArrayList<>(CATCH_GUARD_EXCEPTION_TYPE_LIST.size() + 1);
        argList.add(callerMethodHash);
        argList.addAll(CATCH_GUARD_EXCEPTION_TYPE_LIST);
        return dbOperator.queryList(sql, WriteDbData4MethodCatch.class, argList.toArray());
    }

    // 检查存在的方法
    private void checkExistedMethod(WriteDbData4MethodCall methodCall, WriteDbData4MethodInfo methodInfo) throws IOException {
        JavaCG2AccessFlags methodAccessFlags = new JavaCG2AccessFlags(methodInfo.getAccessFlags());

        String callerClassName = JavaCG2ClassMethodUtil.getClassNameFromMethod(methodCall.getCallerFullMethod());
        // 被调用类使用被调用方法所在的类
        String calleeClassName = JavaCG2ClassMethodUtil.getClassNameFromMethod(methodCall.getCalleeFullMethod());
        // 检查方法修饰符
        if (methodAccessFlags.isPrivate()) {
            // 检查是否为当前类调用，或内部类调用
            if (!callerClassName.equals(calleeClassName)
                    && !classInfoHandler.checkInnerClassAny(callerClassName, calleeClassName)) {
                // 记录存在问题的被调用方法
                recordErrorCalleeMethod(methodCall, "被调用方法为private方法，无法被其他类调用");
            }
        } else if (methodAccessFlags.isProtected()) {
            // 处理protected被调用方法
            String calleeMethodNameWithArgType = JACGClassMethodUtil.getMethodNameWithArgsFromFull(methodCall.getCalleeFullMethod());
            if (!callerClassName.equals(calleeClassName)
                    && !checkExtendsImplClass(calleeClassName, callerClassName)
                    && !JACGCommonNameConstants.METHOD_NAME_WITH_ARG_TYPE_CLONE.equals(calleeMethodNameWithArgType)
                    && !JavaCG2ClassMethodUtil.checkSamePackage(callerClassName, methodInfo.getClassName())
                    && !checkExtendsImplClass(methodInfo.getClassName(), callerClassName)
            ) {
                /*
                    不满足以下情况下调用protected方法时认为异常
                    调用类与被调用类是同一个类
                    调用类是被调用类子类
                    被调用方法为clone()
                    调用方法所在类与被调用方法定义的类同包名
                    调用方法所在类为被调用方法定义的类的子类
                 */
                // 记录存在问题的被调用方法
                recordErrorCalleeMethod(methodCall, "被调用方法为protected方法，调用方法不满足以下任意情况：1、相同的类，2、相同包中的类，3、子类或实现类");
            }
        } else if (!methodAccessFlags.isPublic()) {
            if (!callerClassName.equals(calleeClassName)
                    && !JavaCG2ClassMethodUtil.checkSamePackage(calleeClassName, callerClassName)) {
                // 记录存在问题的被调用方法
                recordErrorCalleeMethod(methodCall, "被调用方法修饰符为default，调用方法不满足以下任意情况：1、相同的类，2、相同包中的类");
            }
        }

        // 检查方法是否静态/非静态
        if (JavaCG2CallTypeEnum.CTE_RAW_INVOKE_STATIC.getType().equals(methodCall.getCallType()) && !methodAccessFlags.isStatic()) {
            // 记录存在问题的被调用方法
            recordErrorCalleeMethod(methodCall, "被调用方法编译时属于静态方法，但目前是非静态方法");
        } else if (!JavaCG2CallTypeEnum.CTE_RAW_INVOKE_STATIC.getType().equals(methodCall.getCallType()) && methodAccessFlags.isStatic()) {
            // 记录存在问题的被调用方法
            recordErrorCalleeMethod(methodCall, "被调用方法编译时属于非静态方法，但目前是静态方法");
        }
    }

    // 记录存在问题的被调用方法（分类+追溯+缓冲记录，最终按调用点序号排序写出）
    private void recordErrorCalleeMethod(WriteDbData4MethodCall methodCall, String reason) throws IOException {
        // 调用方属于“本次会重新编译的项目类”时跳过该调用行
        if (isSkipCompiledProjectCaller(methodCall)) {
            return;
        }
        String callerClassName = JavaCG2ClassMethodUtil.getClassNameFromMethod(methodCall.getCallerFullMethod());
        String calleeClassName = JavaCG2ClassMethodUtil.getClassNameFromMethod(methodCall.getCalleeFullMethod());

        // 命中忽略表达式时跳过（与类级检查使用同一忽略表达式与变量语义：er=调用类，ee=被调用类）
        if (elManager != null && elManager.checkIgnoreJCCClassReference(callerClassName, calleeClassName)) {
            return;
        }

        /*
            catch守护自动标注（仅"找不到类"相关异常：ClassNotFoundException/NoClassDefFoundError/LinkageError）
            调用点落在调用方方法catch以上异常的try代码块内时，在问题描述后追加守护信息（人工复核免查源码）
            仅标注不降级（守护代码正确性仍由人工终审）；编译器产物噪音记录已分流，不再标注
         */
        String recordReason = reason;
        if (!isCompilerProductNoiseReason(reason)) {
            String guardAnnotation = genCatchGuardAnnotation(methodCall);
            if (guardAnnotation != null) {
                recordReason = reason + guardAnnotation;
            }
        }
        WriteDbData4JarInfo callerJarInfo = jarInfoMap.get(methodCall.getCallerJarNum());
        String calleeJarPath = "";
        String calleeJarInnerPath = "";
        if (methodCall.getCalleeJarNum() != null) {
            WriteDbData4JarInfo calleeJarInfo = jarInfoMap.get(methodCall.getCallerJarNum());
            calleeJarPath = calleeJarInfo.getJarFullPath();
            calleeJarInnerPath = calleeJarInfo.getInnerJarPath();
        }

        // 向上追溯调用方是否被项目类依赖
        String callerSimpleClassName = dbOperWrapper.querySimpleClassName(callerClassName);
        UpstreamTraceResult traceResult = upstreamTracer.trace(callerSimpleClassName);
        boolean tracedToProject = traceResult.isHit();

        // 判定记录优先级
        CompatibilityPriorityEnum priority = classifier.classify(callerClassName, calleeClassName, tracedToProject);

        // 生成项目类依赖链（完整类名形式），未追溯到项目类时为空
        StringBuilder dependencyChain = new StringBuilder();
        if (tracedToProject) {
            dependencyChain.append(traceResult.genHitChainFullClassName()).append(">").append(calleeClassName);
        }

        // 判定向上调用链入口类是否满足要求（用于确认缺失的方法是否会被调用到）
        String entryMatchResult = genEntryClassMatchResult(elManager, traceResult);
        // 方法级调用点可达性：从直接调用方沿 method_call 向上追溯
        String methodReachability = traceMethodReachability(methodCall);
        // 仅 b.2（方法问题）生成终点/路径列；b.1/b.3 保持空列
        boolean needPath = !REASON_CALLEE_CLASS_NOT_FOUND.equals(reason) && !isCompilerProductNoiseReason(reason)
                && priority.isNeedReview();
        String[] reachabilityColumns = needPath ? getReachabilityColumnGenerator().gen(methodCall.getCallerFullMethod())
                : ReachabilityColumnFormatter.EMPTY_COLUMNS;

        // 记录加入缓冲（按调用点序号排序后统一写出，保证与全表逐行扫描时输出顺序一致）
        String[] columns = new String[]{
                recordReason,
                methodCall.getCallerFullMethod(),
                methodCall.getCallerReturnType(),
                callerClassName,
                String.valueOf(methodCall.getCallerLineNumber()),
                methodCall.getCallType(),
                callerJarInfo.getJarFullPath(),
                callerJarInfo.getInnerJarPath(),
                methodCall.getCalleeFullMethod(),
                methodCall.getRawReturnType(),
                calleeClassName,
                calleeJarPath,
                calleeJarInnerPath,
                dependencyChain.toString(),
                priority.getCode(),
                entryMatchResult,
                methodReachability,
                reachabilityColumns[0],
                reachabilityColumns[1],
                reachabilityColumns[2],
                reachabilityColumns[3],
                reachabilityColumns[4]
        };
        pendingRecordList.add(new PendingRecord(methodCall.getCallId(), REASON_CALLEE_CLASS_NOT_FOUND.equals(reason),
                isCompilerProductNoiseReason(reason), priority.isNeedReview(), tracedToProject, columns));

        if (pendingRecordList.size() >= MAX_PENDING_RECORD_NUM) {
            // 问题记录数极大时冲刷当前缓冲（输出顺序可能与全表逐行扫描不一致，记录内容不变）
            logger.warn("待写出的检查记录数超过 {}，冲刷当前缓冲（输出顺序可能与全表逐行扫描时不一致）", MAX_PENDING_RECORD_NUM);
            flushPendingRecords();
            pendingRecordList.clear();
        }
    }

    /**
     * 方法级调用点可达性：从直接调用方沿 method_call 向上追溯，判断是否到达项目类（应用 jar）
     * - 到达应用 jar 中的调用方 → 项目类可达
     * - 无调用方 / 达到深度上限仍未到达 / method_call 缺失 → 不可达或证据不足（保守表述）
     */
    private String traceMethodReachability(WriteDbData4MethodCall methodCall) {
        return MethodReachabilityTracer.trace(methodCall.getCallerMethodHash(), methodCallHandler, jarInfoMap, methodReachabilityCache);
    }

    // 冲刷待写出的检查记录（按调用点序号排序，全量文件写全部记录，人工复核/链空汇总按正向信号与链状态分流）
    private void flushPendingRecords() throws IOException {
        if (pendingRecordList.isEmpty()) {
            return;
        }
        pendingRecordList.sort(Comparator.comparingInt(record -> record.callId));
        for (PendingRecord record : pendingRecordList) {
            // 选择全量文件Writer（b.1/b.2/b.3三组）
            WriterSupportHeader fullFileWriter;
            if (record.calleeClassNotFound) {
                fullFileWriter = classNotFoundFullWriter;
            } else if (record.compilerProductNoise) {
                fullFileWriter = compilerProductFullWriter;
            } else {
                fullFileWriter = fullWriter;
            }
            fullFileWriter.writeDataInLine(record.columns);
            if (record.needReview) {
                // 选择人工复核/链空汇总文件Writer
                WriterSupportHeader targetWriter;
                if (record.calleeClassNotFound) {
                    targetWriter = record.tracedToProject ? classNotFoundReviewWriter : classNotFoundEmptyChainWriter;
                } else if (record.compilerProductNoise) {
                    targetWriter = record.tracedToProject ? compilerProductReviewWriter : compilerProductEmptyChainWriter;
                } else {
                    targetWriter = record.tracedToProject ? reviewWriter : emptyChainWriter;
                }
                targetWriter.writeDataInLine(record.columns);
            }
        }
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

    /**
     * 设置被调用方法存在问题结果文件的Writer（人工复核/链空汇总/全量，按序）
     *
     * @param reviewWriter     人工复核结果文件Writer（有正向命中信号且依赖链非空的记录）
     * @param emptyChainWriter 链空汇总结果文件Writer（有正向命中信号但依赖链为空的降级记录）
     * @param fullWriter       全量结果文件Writer（写全部记录，含被过滤的）
     */
    public void setSkipCalleeMethodHashPredicate(Predicate<String> skipCalleeMethodHashPredicate) {
        this.skipCalleeMethodHashPredicate = skipCalleeMethodHashPredicate;
    }

    public void setMethodIssueWriters(WriterSupportHeader reviewWriter, WriterSupportHeader emptyChainWriter, WriterSupportHeader fullWriter) {
        this.reviewWriter = reviewWriter;
        this.emptyChainWriter = emptyChainWriter;
        this.fullWriter = fullWriter;
    }

    /**
     * 设置被调用类未找到结果文件的Writer（人工复核/链空汇总/全量，按序）
     *
     * @param reviewWriter     人工复核结果文件Writer
     * @param emptyChainWriter 链空汇总结果文件Writer
     * @param fullWriter       全量结果文件Writer
     */
    public void setClassNotFoundWriters(WriterSupportHeader reviewWriter, WriterSupportHeader emptyChainWriter, WriterSupportHeader fullWriter) {
        this.classNotFoundReviewWriter = reviewWriter;
        this.classNotFoundEmptyChainWriter = emptyChainWriter;
        this.classNotFoundFullWriter = fullWriter;
    }

    /**
     * 设置编译器产物结果文件的Writer（人工复核/链空汇总/全量，按序）
     * 未设置时命中噪音规则的记录仅写全量文件（兼容旧调用方）
     *
     * @param reviewWriter     人工复核结果文件Writer
     * @param emptyChainWriter 链空汇总结果文件Writer
     * @param fullWriter       全量结果文件Writer
     */
    public void setCompilerProductWriters(WriterSupportHeader reviewWriter, WriterSupportHeader emptyChainWriter, WriterSupportHeader fullWriter) {
        this.compilerProductReviewWriter = reviewWriter;
        this.compilerProductEmptyChainWriter = emptyChainWriter;
        this.compilerProductFullWriter = fullWriter;
    }

    /**
     * 设置javacg2的EL管理器（用于以与解析侧相同的解析忽略表达式判断被调用方法是否被解析侧跳过）
     *
     * @param javaCG2ElManager javacg2的EL管理器
     */
    public void setJavaCG2ElManager(JavaCG2ElManager javaCG2ElManager) {
        this.javaCG2ElManager = javaCG2ElManager;
    }

    /**
     * 设置兼容性检查忽略EL管理器（与类级检查使用同一忽略表达式，er=调用类，ee=被调用类）
     *
     * @param elManager 兼容性检查忽略EL管理器
     */
    public void setElManager(ElManager elManager) {
        this.elManager = elManager;
    }

    public void setClassifier(CompatibilityRecordClassifier classifier) {
        this.classifier = classifier;
    }

    public void setUpstreamTracer(ClassUpstreamTracer upstreamTracer) {
        this.upstreamTracer = upstreamTracer;
    }

    // 待写出的检查记录（被调方驱动扫描产生的记录先缓冲，最终按调用点序号排序写出）
    private static class PendingRecord {
        // 调用点序号（排序依据，与全表逐行扫描时的输出顺序一致）
        private final int callId;
        // 是否为"被调用类未找到"（写入单独的结果文件组）
        private final boolean calleeClassNotFound;
        // 是否命中编译器产物噪音规则（写入b.3结果文件组，不进入b.2人工复核）
        private final boolean compilerProductNoise;
        // 是否有正向命中信号（写入人工复核/链空汇总文件）
        private final boolean needReview;
        // 依赖链是否非空（人工复核/链空汇总分流依据）
        private final boolean tracedToProject;
        // 记录各列的值
        private final String[] columns;

        private PendingRecord(int callId, boolean calleeClassNotFound, boolean compilerProductNoise, boolean needReview, boolean tracedToProject, String[] columns) {
            this.callId = callId;
            this.calleeClassNotFound = calleeClassNotFound;
            this.compilerProductNoise = compilerProductNoise;
            this.needReview = needReview;
            this.tracedToProject = tracedToProject;
            this.columns = columns;
        }
    }
}
