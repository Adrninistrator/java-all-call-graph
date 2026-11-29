package com.adrninistrator.jacg.compatibility.runner;

import com.adrninistrator.jacg.common.JACGConstants;
import com.adrninistrator.jacg.compatibility.CompatibilityOutputDirUtil;
import com.adrninistrator.jacg.compatibility.CompatibilityRecordClassifier;
import com.adrninistrator.jacg.compatibility.JarKindEnum;
import com.adrninistrator.jacg.compatibility.ProjectClassExpression;
import com.adrninistrator.jacg.compatibility.ProjectClassJudge;
import com.adrninistrator.jacg.compatibility.handler.CalleeMethodCheckHandler;
import com.adrninistrator.jacg.compatibility.handler.CompatibilityPreflightChecker;
import com.adrninistrator.jacg.compatibility.handler.DupClassCheckHandler;
import com.adrninistrator.jacg.compatibility.handler.UsedOtherFieldCheckHandler;
import com.adrninistrator.jacg.compatibility.prefilter.CalleeMethodSkipDecider;
import com.adrninistrator.jacg.compatibility.prefilter.CompatibilityBatchPreEvaluator;
import com.adrninistrator.jacg.compatibility.trace.ClassUpstreamTracer;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.conf.enums.ConfigCompatKeyEnum;
import com.adrninistrator.jacg.conf.enums.ConfigDbKeyEnum;
import com.adrninistrator.jacg.conf.enums.OtherConfigFileUseListEnum;
import com.adrninistrator.jacg.dboper.DbInitializer;
import com.adrninistrator.jacg.dboper.DbOperWrapper;
import com.adrninistrator.jacg.dto.compatibility.CompatPreflightCheckItem;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4JarInfo;
import com.adrninistrator.jacg.el.enums.ElConfigEnum;
import com.adrninistrator.jacg.el.manager.ElManager;
import com.adrninistrator.jacg.handler.classes.ClassInfoHandler;
import com.adrninistrator.jacg.runner.base.AbstractRunner;
import com.adrninistrator.jacg.writer.WriterSupportHeader;
import com.adrninistrator.javacg2.conf.JavaCG2ConfigureWrapper;
import com.adrninistrator.javacg2.el.enums.JavaCG2ElConfigEnum;
import com.adrninistrator.javacg2.el.manager.JavaCG2ElManager;
import com.adrninistrator.javacg2.util.JavaCG2Util;
import org.apache.commons.io.IOUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.File;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * @author adrninistrator
 * @date 2024/12/5
 * @description: Jar兼容性检查入口类
 */
public class RunnerJarCompatibilityCheck extends AbstractRunner {
    private static final Logger logger = LoggerFactory.getLogger(RunnerJarCompatibilityCheck.class);

    /*
          jar文件信息Map
          key jar文件序号
          value   jar文件信息
       */
    protected final Map<Integer, WriteDbData4JarInfo> jarInfoMap = new HashMap<>();

    // 最近一次预检明细（执行失败时供调用方返回诊断信息）
    protected List<CompatPreflightCheckItem> preflightCheckItems = new ArrayList<>();

    protected List<DbOperWrapper> otherDbOperWrapperList;

    /*
        javacg2的配置包装（可选）
        用于生成解析忽略表达式对应的EL管理器，使检查侧与解析侧使用同一表达式判断被跳过解析的方法（默认表达式即hashCode()/equals(java.lang.Object)）
        未设置时使用默认配置文件中的表达式；主库使用自定义解析忽略表达式生成时应传入生成主库时使用的配置包装
     */
    private JavaCG2ConfigureWrapper javaCG2ConfigureWrapper;

    public RunnerJarCompatibilityCheck(ConfigureWrapper configureWrapper) {
        super(configureWrapper);
    }

    @Override
    protected void configConfigureWrapper(ConfigureWrapper configureWrapper) {
        // 兼容性检查统一使用固定表名：app.name、db.table.suffix 清空、强制 H2
        configureWrapper.useEmptyAppNameH2Db();
    }

    /**
     * 设置javacg2的配置包装（用于以与解析侧相同的解析忽略表达式判断被调用方法是否被解析侧跳过）
     *
     * @param javaCG2ConfigureWrapper javacg2的配置包装，传入生成主库时使用的配置包装
     */
    public void setJavaCG2ConfigureWrapper(JavaCG2ConfigureWrapper javaCG2ConfigureWrapper) {
        this.javaCG2ConfigureWrapper = javaCG2ConfigureWrapper;
    }

    public List<CompatPreflightCheckItem> getPreflightCheckItems() {
        return preflightCheckItems;
    }

    @Override
    protected boolean needGenerateExcel() {
        // 检查结果文件需要转换为Excel（handle 中会调用 textFileToExcel），必须返回 true 以初始化 excelWidthPx
        return true;
    }

    @Override
    protected boolean preHandle() {
        // 创建保存输出文件的目录
        if (!createOutputDir(JACGConstants.DIR_OUTPUT_JAR_COMPATIBILITY)) {
            return false;
        }

        /*
            执行前体检（防呆）：FAIL 项阻断执行
            完整模式不解析jar（主库已由外部写入），jar_dir 体检跳过；
            快速模式由子类 RunnerJarCompatibilityCheckFast 以完整的 jar_dir 配置执行体检
         */
        List<CompatPreflightCheckItem> itemList = new CompatibilityPreflightChecker(new JavaCG2ConfigureWrapper(false, null), configureWrapper, false).check();
        preflightCheckItems = itemList;
        if (!CompatibilityPreflightChecker.isAllPass(itemList)) {
            logger.error("执行前体检未通过，存在 FAIL 项，已阻断执行（可在日志中搜索“体检项 [FAIL]”查看对应失败原因）");
            return false;
        }

        // 体检通过后再清理历史结果目录（结果文件较大，避免长期占用磁盘）
        File currentOutputDir = new File(currentOutputDirPath);
        CompatibilityOutputDirUtil.cleanupOldResultDirs(currentOutputDir.getParent(),
                CompatibilityOutputDirUtil.DEFAULT_KEEP_NUM, currentOutputDirPath);

        // 生成数据库包装类列表
        otherDbOperWrapperList = genOtherDbOperWrapperList();
        return true;
    }

    @Override
    protected void handle() {
        long handleStartTime = System.currentTimeMillis();
        // 查询解析的jar文件信息
        queryJarInfoMap();
        logger.info("阶段耗时 查询jar信息 {}ms", System.currentTimeMillis() - handleStartTime);

        try (DupClassCheckHandler dupClassCheckHandler = new DupClassCheckHandler(configureWrapper);
             CalleeMethodCheckHandler calleeMethodCheckHandler = new CalleeMethodCheckHandler(configureWrapper);
             UsedOtherFieldCheckHandler usedOtherFieldCheckHandler = new UsedOtherFieldCheckHandler(configureWrapper);
             ElManager elManager = new ElManager(configureWrapper, ElConfigEnum.values(), currentOutputDirPath)) {
            dupClassCheckHandler.setCurrentOutputDirPath(currentOutputDirPath);
            dupClassCheckHandler.setJarInfoMap(jarInfoMap);
            // 检查重复同名类
            long dupClassStartTime = System.currentTimeMillis();
            if (!dupClassCheckHandler.check()) {
                recordTaskFail();
                return;
            }
            long dupClassCost = System.currentTimeMillis() - dupClassStartTime;
            logger.info("阶段耗时 重复同名类检查 {}ms", dupClassCost);

            // 检查方法调用中的调用方法（分类器+追溯器+两类别各三文件分流输出：被调用类未找到/被调用方法问题）
            CompatibilityRecordClassifier classifier = new CompatibilityRecordClassifier(elManager);
            // 向上追溯器懒加载：仅在首次需要生成依赖链（发现缺失引用）时执行预计算，无缺失引用时省去该步骤
            ClassUpstreamTracer upstreamTracer = genUpstreamTracer(elManager);

            // 解析忽略表达式与解析侧使用同一配置（解析侧跳过解析的方法不会写入任何method_info，检查侧不判定其存在性）
            JavaCG2ConfigureWrapper elConfWrapper = javaCG2ConfigureWrapper != null ? javaCG2ConfigureWrapper : new JavaCG2ConfigureWrapper(false, null);
            JavaCG2ElManager javaCG2ElManager = new JavaCG2ElManager(elConfWrapper,
                    new JavaCG2ElConfigEnum[]{JavaCG2ElConfigEnum.ECE_PARSE_IGNORE_METHOD}, currentOutputDirPath);

            String calleeReviewFilePath = currentOutputDirPath + File.separator + CalleeMethodCheckHandler.FILE_NAME_REVIEW;
            String calleeEmptyChainFilePath = currentOutputDirPath + File.separator + CalleeMethodCheckHandler.FILE_NAME_EMPTY_CHAIN;
            String calleeAllFilePath = currentOutputDirPath + File.separator + CalleeMethodCheckHandler.FILE_NAME_ALL;
            String classNotFoundReviewFilePath = currentOutputDirPath + File.separator + CalleeMethodCheckHandler.FILE_NAME_CLASS_NOT_FOUND_REVIEW;
            String classNotFoundEmptyChainFilePath = currentOutputDirPath + File.separator + CalleeMethodCheckHandler.FILE_NAME_CLASS_NOT_FOUND_EMPTY_CHAIN;
            String classNotFoundAllFilePath = currentOutputDirPath + File.separator + CalleeMethodCheckHandler.FILE_NAME_CLASS_NOT_FOUND_ALL;
            // 编译器产物结果文件（命中噪音规则的记录降级至此，b.3）
            String compilerProductReviewFilePath = currentOutputDirPath + File.separator + CalleeMethodCheckHandler.FILE_NAME_COMPILER_PRODUCT_REVIEW;
            String compilerProductEmptyChainFilePath = currentOutputDirPath + File.separator + CalleeMethodCheckHandler.FILE_NAME_COMPILER_PRODUCT_EMPTY_CHAIN;
            String compilerProductAllFilePath = currentOutputDirPath + File.separator + CalleeMethodCheckHandler.FILE_NAME_COMPILER_PRODUCT_ALL;
            WriterSupportHeader calleeReviewWriter = null;
            WriterSupportHeader calleeEmptyChainWriter = null;
            WriterSupportHeader calleeAllWriter = null;
            WriterSupportHeader classNotFoundReviewWriter = null;
            WriterSupportHeader classNotFoundEmptyChainWriter = null;
            WriterSupportHeader classNotFoundAllWriter = null;
            WriterSupportHeader compilerProductReviewWriter = null;
            WriterSupportHeader compilerProductEmptyChainWriter = null;
            WriterSupportHeader compilerProductAllWriter = null;
            // 候选预筛/批量预评估（配置 compat.candidate.prefilter 或 compat.check.batch.preload 时构建；失败自动回退全量检查）
            CalleeMethodSkipDecider skipDecider = null;
            try {
                calleeReviewWriter = new WriterSupportHeader(calleeReviewFilePath, CalleeMethodCheckHandler.FILE_HEADER);
                calleeEmptyChainWriter = new WriterSupportHeader(calleeEmptyChainFilePath, CalleeMethodCheckHandler.FILE_HEADER);
                calleeAllWriter = new WriterSupportHeader(calleeAllFilePath, CalleeMethodCheckHandler.FILE_HEADER);
                classNotFoundReviewWriter = new WriterSupportHeader(classNotFoundReviewFilePath, CalleeMethodCheckHandler.FILE_HEADER);
                classNotFoundEmptyChainWriter = new WriterSupportHeader(classNotFoundEmptyChainFilePath, CalleeMethodCheckHandler.FILE_HEADER);
                classNotFoundAllWriter = new WriterSupportHeader(classNotFoundAllFilePath, CalleeMethodCheckHandler.FILE_HEADER);
                compilerProductReviewWriter = new WriterSupportHeader(compilerProductReviewFilePath, CalleeMethodCheckHandler.FILE_HEADER);
                compilerProductEmptyChainWriter = new WriterSupportHeader(compilerProductEmptyChainFilePath, CalleeMethodCheckHandler.FILE_HEADER);
                compilerProductAllWriter = new WriterSupportHeader(compilerProductAllFilePath, CalleeMethodCheckHandler.FILE_HEADER);

                calleeMethodCheckHandler.setOtherDbOperWrapperList(otherDbOperWrapperList);
                calleeMethodCheckHandler.setCurrentOutputDirPath(currentOutputDirPath);
                calleeMethodCheckHandler.setJarInfoMap(jarInfoMap);
                calleeMethodCheckHandler.setClassifier(classifier);
                calleeMethodCheckHandler.setUpstreamTracer(upstreamTracer);
                calleeMethodCheckHandler.setJavaCG2ElManager(javaCG2ElManager);
                calleeMethodCheckHandler.setElManager(elManager);
                calleeMethodCheckHandler.setMethodIssueWriters(calleeReviewWriter, calleeEmptyChainWriter, calleeAllWriter);
                calleeMethodCheckHandler.setClassNotFoundWriters(classNotFoundReviewWriter, classNotFoundEmptyChainWriter, classNotFoundAllWriter);
                calleeMethodCheckHandler.setCompilerProductWriters(compilerProductReviewWriter, compilerProductEmptyChainWriter, compilerProductAllWriter);
                // 候选预筛/批量预评估：构建成功后把“可跳过方法”判定传给检查实现
                skipDecider = genSkipDecider();
                if (skipDecider != null) {
                    calleeMethodCheckHandler.setSkipCalleeMethodHashPredicate(skipDecider::isSkippable);
                }
                calleeMethodCheckHandler.init();
                long calleeStartTime = System.currentTimeMillis();
                if (!calleeMethodCheckHandler.check()) {
                    recordTaskFail();
                    return;
                }
                logger.info("阶段耗时 方法调用检查 {}ms", System.currentTimeMillis() - calleeStartTime);
            } catch (Exception e) {
                logger.error("检查方法调用出现异常 ", e);
                recordTaskFail();
                return;
            } finally {
                // 清理候选预筛/批量预评估
                if (skipDecider != null) {
                    skipDecider.close();
                    skipDecider = null;
                }
                IOUtils.closeQuietly(calleeReviewWriter);
                IOUtils.closeQuietly(calleeEmptyChainWriter);
                IOUtils.closeQuietly(calleeAllWriter);
                IOUtils.closeQuietly(classNotFoundReviewWriter);
                IOUtils.closeQuietly(classNotFoundEmptyChainWriter);
                IOUtils.closeQuietly(classNotFoundAllWriter);
                IOUtils.closeQuietly(compilerProductReviewWriter);
                IOUtils.closeQuietly(compilerProductEmptyChainWriter);
                IOUtils.closeQuietly(compilerProductAllWriter);
            }

            // 打印各优先级记录数统计
            logger.info("兼容性检查方法级记录优先级统计 {}", classifier.genCountSummary());

            // 非空结果文件转换为Excel
            for (String filePath : new String[]{calleeReviewFilePath, calleeEmptyChainFilePath, calleeAllFilePath,
                    classNotFoundReviewFilePath, classNotFoundEmptyChainFilePath, classNotFoundAllFilePath,
                    compilerProductReviewFilePath, compilerProductEmptyChainFilePath, compilerProductAllFilePath}) {
                File file = new File(filePath);
                if (file.isFile() && file.length() > 0) {
                    textFileToExcel(filePath);
                }
            }

            // 检查被其他类使用的字段
            usedOtherFieldCheckHandler.setOtherDbOperWrapperList(otherDbOperWrapperList);
            usedOtherFieldCheckHandler.setCurrentOutputDirPath(currentOutputDirPath);
            usedOtherFieldCheckHandler.setJarInfoMap(jarInfoMap);
            usedOtherFieldCheckHandler.setElManager(elManager);
            // 传入向上追溯器（生成使用字段的方法的向上调用链与入口类满足要求判定）
            usedOtherFieldCheckHandler.setUpstreamTracer(upstreamTracer);
            usedOtherFieldCheckHandler.init();
            long fieldStartTime = System.currentTimeMillis();
            if (!usedOtherFieldCheckHandler.check()) {
                recordTaskFail();
            }
            logger.info("阶段耗时 字段使用检查 {}ms", System.currentTimeMillis() - fieldStartTime);
            logger.info("阶段耗时 检查总耗时 {}ms", System.currentTimeMillis() - handleStartTime);
        }
    }

    @Override
    // 结束前的处理
    protected void beforeExit() {
        super.beforeExit();
        // 结束前关闭数据源
        if (otherDbOperWrapperList != null) {
            for (DbOperWrapper tmpDbOperWrapper : otherDbOperWrapperList) {
                tmpDbOperWrapper.getDbOperator().closeDs(this);
            }
        }
    }

    @Override
    protected boolean checkH2DbFile() {
        // 检查H2数据库文件是否可写，不允许文件不存在
        return checkH2DbFileWritable(false);
    }

    /**
     * 是否需要操作数据库
     *
     * @return true: 需要操作数据库 false: 不需要操作数据库
     */
    @Override
    protected boolean handleDb() {
        return true;
    }

    // 查询解析的jar文件信息
    protected void queryJarInfoMap() {
        List<WriteDbData4JarInfo> jarInfoList = jarInfoHandler.queryAllJarInfo();
        for (WriteDbData4JarInfo jarInfo : jarInfoList) {
            jarInfoMap.put(jarInfo.getJarNum(), jarInfo);
        }
    }

    // 生成其他的数据库包装类列表
    /*
        生成兼容性检查批量预评估（结果等价，堆过小时回退全量检查）
        仅依赖主库+环境库的 method_info 与 method_call，不扫描 jar；构建失败返回null，调用方回退为全量检查
     */
    private CalleeMethodSkipDecider genSkipDecider() {
        // 预评估峰值内存约 170–300MB，堆过小时直接回退全量检查，避免与检查工作集叠加 OOM
        long maxMemory = Runtime.getRuntime().maxMemory();
        if (maxMemory > 0 && maxMemory < 1024L * 1024 * 1024) {
            logger.warn("批量预评估需要约 200–300MB 内存，当前最大堆 {}MB，跳过并回退全量检查",
                    maxMemory / 1024 / 1024);
            return null;
        }
        logger.info("开始构建兼容性检查批量预评估");
        CompatibilityBatchPreEvaluator batchPreEvaluator = new CompatibilityBatchPreEvaluator(dbOperWrapper, otherDbOperWrapperList, true);
        if (batchPreEvaluator.build()) {
            return batchPreEvaluator;
        }
        batchPreEvaluator.close();
        return null;
    }

    private List<DbOperWrapper> genOtherDbOperWrapperList() {
        List<String> otherH2DbFilePathList = configureWrapper.getOtherConfigList(OtherConfigFileUseListEnum.OCFULE_COMPATIBILITY_OTHER_H2_DB_PATH);
        List<DbOperWrapper> otherDbOperWrapperList = new ArrayList<>();
        if (JavaCG2Util.isCollectionEmpty(otherH2DbFilePathList)) {
            return otherDbOperWrapperList;
        }
        for (String h2DbFilePath : otherH2DbFilePathList) {
            ConfigureWrapper tmpConfigureWrapper = new ConfigureWrapper();
            // 使用H2数据库文件，app.name留空（表名固定为 jacg_关键字）
            tmpConfigureWrapper.useEmptyAppNameH2Db();
            tmpConfigureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_H2_FILE_PATH, h2DbFilePath);
            // 访问其他H2数据库时，使用只读模式
            DbOperWrapper tmpDbOperWrapper = DbInitializer.genDbOperWrapper(tmpConfigureWrapper, false, true, this);
            otherDbOperWrapperList.add(tmpDbOperWrapper);
        }
        return otherDbOperWrapperList;
    }

    // 创建类向上追溯器（项目类范围表达式优先；未配置表达式时沿用内置结构识别）
    protected ClassUpstreamTracer genUpstreamTracer(ElManager elManager) {
        int maxTraceDepth = configureWrapper.getMainConfig(ConfigCompatKeyEnum.CKE_COMPAT_TRACE_DEPTH_LIMIT);
        if (maxTraceDepth <= 0) {
            // 小于等于0代表不限制深度
            maxTraceDepth = Integer.MAX_VALUE;
        }

        // 仅将有效表达式视为已配置（配置文件可能只有注释）
        ProjectClassExpression projectClassExpression = ProjectClassExpression.from(elManager, configureWrapper);
        if (projectClassExpression != null) {
            Set<Integer> projectJarNumSet = chooseProjectJarNumSetByExpression(projectClassExpression);
            logger.info("使用项目类范围表达式，项目jar序号 {}", projectJarNumSet);
            return new ClassUpstreamTracer(dbOperWrapper, projectJarNumSet, maxTraceDepth);
        }

        logger.info("未配置项目类范围表达式，使用内置结构识别");
        return new ClassUpstreamTracer(dbOperWrapper, chooseProjectJarNumSet(), maxTraceDepth);
    }

    // 按项目类范围表达式逐类判定，收集项目类所在 jar
    protected Set<Integer> chooseProjectJarNumSetByExpression(ProjectClassExpression projectClassExpression) {
        Set<Integer> projectJarNumSet = new HashSet<>();
        ClassInfoHandler classInfoHandler = new ClassInfoHandler(dbOperWrapper);
        List<com.adrninistrator.jacg.dto.writedb.WriteDbData4ClassInfo> classInfoList =
                classInfoHandler.queryClassInfoByJarNums(jarInfoMap.keySet());
        for (com.adrninistrator.jacg.dto.writedb.WriteDbData4ClassInfo classInfo : classInfoList) {
            WriteDbData4JarInfo jarInfo = jarInfoMap.get(classInfo.getJarNum());
            if (jarInfo == null) {
                continue;
            }
            Boolean result = projectClassExpression.isProjectClass(jarInfo.getJarType(), jarInfo.getJarFullPath(),
                    jarInfo.getInnerJarPath(), classInfo.getClassPathInJar(), classInfo.getClassName());
            if (Boolean.TRUE.equals(result)) {
                projectJarNumSet.add(jarInfo.getJarNum());
            }
        }
        if (projectJarNumSet.isEmpty()) {
            logger.warn("项目类范围表达式未命中任何类，检查表达式与变量");
        }
        return projectJarNumSet;
    }

    // 未配置表达式时，按构建结构区分项目 jar
    protected Set<Integer> chooseProjectJarNumSet() {
        Set<Integer> projectJarNumSet = new HashSet<>();
        for (WriteDbData4JarInfo jarInfo : jarInfoMap.values()) {
            if (ProjectClassJudge.judgeJarKind(jarInfo.getJarType(), jarInfo.getJarFullPath(),
                    jarInfo.getInnerJarPath(), null) == JarKindEnum.APP_JAR) {
                projectJarNumSet.add(jarInfo.getJarNum());
            }
        }
        logger.info("项目jar序号 {}", projectJarNumSet);
        return projectJarNumSet;
    }
}
