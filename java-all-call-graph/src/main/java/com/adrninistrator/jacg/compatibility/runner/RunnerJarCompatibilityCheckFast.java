package com.adrninistrator.jacg.compatibility.runner;

import com.adrninistrator.jacg.compatibility.CompatNoDbModeEnum;
import com.adrninistrator.jacg.compatibility.CompatibilityPriorityEnum;
import com.adrninistrator.jacg.compatibility.CompatibilityRecordClassifier;
import com.adrninistrator.jacg.compatibility.handler.ClassReferenceCheckHandler;
import com.adrninistrator.jacg.compatibility.handler.CompatibilityPreflightChecker;
import com.adrninistrator.jacg.compatibility.handler.DupClassCheckHandler;
import com.adrninistrator.jacg.compatibility.handler.DupClassReferenceCheckHandler;
import com.adrninistrator.jacg.compatibility.nodb.CompatNoDbClassLevelChecker;
import com.adrninistrator.jacg.compatibility.trace.ClassUpstreamTracer;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.dto.compatibility.CompatPreflightCheckItem;
import com.adrninistrator.jacg.el.enums.ElConfigEnum;
import com.adrninistrator.jacg.el.manager.ElManager;
import com.adrninistrator.jacg.runner.RunnerWriteDbOnlyClassMode;
import com.adrninistrator.jacg.writer.WriterSupportHeader;
import com.adrninistrator.javacg2.common.JavaCG2Constants;
import com.adrninistrator.javacg2.conf.JavaCG2ConfigureWrapper;
import org.apache.commons.io.IOUtils;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.File;
import java.util.List;

/**
 * @author adrninistrator
 * @date 2025/8/9
 * @description: Jar兼容性检查入口类，快速模式，仅检查被使用的类是否存在
 * 检查结果按优先级拆分为多个文件：P0-内置高危规则命中，P2-关注范围内，P3-其余（P1框架自动执行相关在后续阶段接入）
 */
public class RunnerJarCompatibilityCheckFast extends RunnerJarCompatibilityCheck {
    private static final Logger logger = LoggerFactory.getLogger(RunnerJarCompatibilityCheckFast.class);

    public static final String FILE_NAME = "1.被引用的不存在的类信息" + JavaCG2Constants.EXT_MD;
    // 需人工复核的结果文件（只含有正向命中信号且依赖链非空的记录）
    public static final String FILE_NAME_REVIEW = StringUtils.substringBeforeLast(FILE_NAME, JavaCG2Constants.EXT_MD) + "_人工复核" + JavaCG2Constants.EXT_MD;
    // 链空汇总的结果文件（有正向命中信号但依赖链为空的降级记录，供抽查）
    public static final String FILE_NAME_EMPTY_CHAIN = StringUtils.substringBeforeLast(FILE_NAME, JavaCG2Constants.EXT_MD) + "_链空汇总" + JavaCG2Constants.EXT_MD;
    // 全量结果文件（含被过滤的记录）
    public static final String FILE_NAME_ALL = StringUtils.substringBeforeLast(FILE_NAME, JavaCG2Constants.EXT_MD) + "_全量" + JavaCG2Constants.EXT_MD;
    public static final String[] FILE_HEADER_ARRAY = new String[]{
            "引用类名",
            "引用类（及对应外部类）上的@ConditionalOnClass注解属性",
            "引用类在jar文件中的路径",
            "引用类所在jar文件路径",
            "引用类所在jar文件内部路径",
            "被引用的类名",
            "项目类依赖链（最顶层项目类>…>直接引用方>被引用的类）",
            "优先级",
            // A2引用位置（Jar兼容性检查）：被引用类在引用类中的引用位置，多值以,分隔
            // supertype=超类/接口（链接期失败） field_type=字段类型 method_signature=方法签名 annotation=注解 method_body=方法体
            "引用位置",
    };
    public static final String FILE_HEADER = StringUtils.join(FILE_HEADER_ARRAY, JavaCG2Constants.FLAG_TAB);

    private final JavaCG2ConfigureWrapper javaCG2ConfigureWrapper;

    private boolean skipWriteDb;

    // 类级无主库模式：方法级解析产物目录（非空且开关开启时不写 class-only H2）
    private File noDbParserOutputDir;

    public RunnerJarCompatibilityCheckFast(JavaCG2ConfigureWrapper javaCG2ConfigureWrapper, ConfigureWrapper configureWrapper) {
        super(configureWrapper);
        this.javaCG2ConfigureWrapper = javaCG2ConfigureWrapper;
    }

    public void setNoDbParserOutputDir(File noDbParserOutputDir) {
        this.noDbParserOutputDir = noDbParserOutputDir;
    }

    @Override
    protected boolean preHandle() {
        if (!super.preHandle()) {
            return false;
        }
        // 执行前体检（防呆）：FAIL 项阻断执行
        List<CompatPreflightCheckItem> itemList = new CompatibilityPreflightChecker(javaCG2ConfigureWrapper, configureWrapper).check();
        preflightCheckItems = itemList;
        if (!CompatibilityPreflightChecker.isAllPass(itemList)) {
            logger.error("执行前体检未通过，存在 FAIL 项，已阻断执行（可在日志中搜索“体检项 [FAIL]”查看对应失败原因）");
            return false;
        }
        return true;
    }

    @Override
    protected void handle() {
        long handleStartTime = System.currentTimeMillis();
        // 类级无主库模式：复用方法级解析产物直接生成结果文件，不写 class-only H2、不做 DB 检查
        if (noDbParserOutputDir != null && noDbParserOutputDir.isDirectory()
                && CompatNoDbModeEnum.get(configureWrapper).isUseClassCheckNoDb()) {
            CompatNoDbClassLevelChecker checker = new CompatNoDbClassLevelChecker(configureWrapper, noDbParserOutputDir, currentOutputDirPath);
            if (checker.check()) {
                String[] resultFileNames = new String[]{
                        FILE_NAME_REVIEW, FILE_NAME_EMPTY_CHAIN, FILE_NAME_ALL,
                        DupClassCheckHandler.FILE_NAME_DUP_CLASS_INFO,
                        DupClassCheckHandler.FILE_NAME_JAR_CONTAINS_DUP_CLASS};
                for (String fileName : resultFileNames) {
                    File file = new File(currentOutputDirPath, fileName);
                    if (file.isFile() && file.length() > 0) {
                        textFileToExcel(file.getAbsolutePath());
                    }
                }
                logger.info("类级无主库检查完成，耗时 {}ms", System.currentTimeMillis() - handleStartTime);
                return;
            }
            logger.warn("类级无主库检查失败，回退 class-only H2 路径");
        }
        if (skipWriteDb) {
            logger.info("跳过写入数据库步骤");
        } else {
            // 仅解析类相关信息并写入数据库
            RunnerWriteDbOnlyClassMode runnerWriteDbOnlyClassMode = new RunnerWriteDbOnlyClassMode(javaCG2ConfigureWrapper, configureWrapper);
            if (!runnerWriteDbOnlyClassMode.run()) {
                recordTaskFail();
                return;
            }
        }

        // 查询解析的jar文件信息
        queryJarInfoMap();
        logger.info("阶段耗时[类级] 查询jar信息 {}ms", System.currentTimeMillis() - handleStartTime);

        try (ElManager elManager = new ElManager(configureWrapper, ElConfigEnum.values(), currentOutputDirPath);
             ClassReferenceCheckHandler classReferenceCheckHandler = new ClassReferenceCheckHandler(configureWrapper);
             DupClassReferenceCheckHandler dupClassReferenceCheckHandler = new DupClassReferenceCheckHandler(configureWrapper)) {
            // 创建兼容性检查记录分类器
            CompatibilityRecordClassifier classifier = new CompatibilityRecordClassifier(elManager);
            if (classifier.isFocusExpressionExists()) {
                logger.info("已配置关注范围表达式，检查结果按优先级拆分为多个文件");
            } else {
                logger.info("未配置关注范围表达式，检查结果仅区分P0（内置高危规则）与P3（其余）");
            }

            // 创建三个结果文件的Writer：人工复核（有正向信号且链非空）+ 链空汇总（有正向信号但链空）+ 全量（含被过滤的记录）
            String reviewFilePath = currentOutputDirPath + File.separator + FILE_NAME_REVIEW;
            String emptyChainFilePath = currentOutputDirPath + File.separator + FILE_NAME_EMPTY_CHAIN;
            String fullFilePath = currentOutputDirPath + File.separator + FILE_NAME_ALL;
            WriterSupportHeader reviewWriter = new WriterSupportHeader(reviewFilePath, FILE_HEADER);
            WriterSupportHeader emptyChainWriter = new WriterSupportHeader(emptyChainFilePath, FILE_HEADER);
            WriterSupportHeader fullWriter = new WriterSupportHeader(fullFilePath, FILE_HEADER);
            try {
                // 创建类向上追溯器（懒加载：首次需要生成依赖链时预计算，无缺失引用时省去预计算）
                ClassUpstreamTracer upstreamTracer = genUpstreamTracer(elManager);

                classReferenceCheckHandler.setOtherDbOperWrapperList(otherDbOperWrapperList);
                classReferenceCheckHandler.setCurrentOutputDirPath(currentOutputDirPath);
                classReferenceCheckHandler.setJarInfoMap(jarInfoMap);
                classReferenceCheckHandler.setClassifier(classifier);
                classReferenceCheckHandler.setReviewWriter(reviewWriter);
                classReferenceCheckHandler.setEmptyChainWriter(emptyChainWriter);
                classReferenceCheckHandler.setFullWriter(fullWriter);
                classReferenceCheckHandler.setUpstreamTracer(upstreamTracer);
                classReferenceCheckHandler.setElManager(elManager);
                classReferenceCheckHandler.setUseBatchReference(true);
                classReferenceCheckHandler.init();
                long classRefStartTime = System.currentTimeMillis();
                if (!classReferenceCheckHandler.check()) {
                    recordTaskFail();
                    return;
                }
                logger.info("阶段耗时[类级] 被引用类存在性检查 {}ms", System.currentTimeMillis() - classRefStartTime);

                dupClassReferenceCheckHandler.setOtherDbOperWrapperList(otherDbOperWrapperList);
                dupClassReferenceCheckHandler.setCurrentOutputDirPath(currentOutputDirPath);
                dupClassReferenceCheckHandler.setJarInfoMap(jarInfoMap);
                dupClassReferenceCheckHandler.setClassifier(classifier);
                dupClassReferenceCheckHandler.setReviewWriter(reviewWriter);
                dupClassReferenceCheckHandler.setEmptyChainWriter(emptyChainWriter);
                dupClassReferenceCheckHandler.setFullWriter(fullWriter);
                dupClassReferenceCheckHandler.setUpstreamTracer(upstreamTracer);
                dupClassReferenceCheckHandler.init();
                long dupRefStartTime = System.currentTimeMillis();
                if (!dupClassReferenceCheckHandler.check()) {
                    recordTaskFail();
                    return;
                }
                logger.info("阶段耗时[类级] 重复同名类引用检查 {}ms", System.currentTimeMillis() - dupRefStartTime);

                // a.1/a.2 重复同名类报告：class-only DB 已包含 class_info/dup_class_info/class_name，
                // 直接复用完整主库的 DupClassCheckHandler；class-only 库无 method_info/field_info 时 a.3 为空
                try (DupClassCheckHandler dupClassCheckHandler = new DupClassCheckHandler(configureWrapper)) {
                    dupClassCheckHandler.setCurrentOutputDirPath(currentOutputDirPath);
                    dupClassCheckHandler.setJarInfoMap(jarInfoMap);
                    long dupClassStartTime = System.currentTimeMillis();
                    if (!dupClassCheckHandler.check()) {
                        recordTaskFail();
                        return;
                    }
                    logger.info("阶段耗时[类级] 重复同名类信息检查 {}ms", System.currentTimeMillis() - dupClassStartTime);
                }
                logger.info("阶段耗时[类级] 检查总耗时 {}ms", System.currentTimeMillis() - handleStartTime);
            } finally {
                IOUtils.closeQuietly(reviewWriter);
                IOUtils.closeQuietly(emptyChainWriter);
                IOUtils.closeQuietly(fullWriter);
            }

            // 打印各优先级记录数统计
            logger.info("兼容性检查记录优先级统计 {}", classifier.genCountSummary());

            // 非空结果文件转换为Excel
            for (String filePath : new String[]{reviewFilePath, emptyChainFilePath, fullFilePath}) {
                File file = new File(filePath);
                if (file.isFile() && file.length() > 0) {
                    textFileToExcel(filePath);
                }
            }
        } catch (Exception e) {
            logger.error("error ", e);
            recordTaskFail();
            return;
        }

        }

    
    // 生成按优先级拆分的输出文件名（旧版按优先级拆分文件时使用）
    private String genPriorityFileName(CompatibilityPriorityEnum priority) {
        return StringUtils.substringBeforeLast(FILE_NAME, JavaCG2Constants.EXT_MD) + "_" + priority.getCode() + JavaCG2Constants.EXT_MD;
    }

    /**
     * 对当前使用的配置进行自定义设置，适用于在构造函数中需要修改的场景
     *
     * @param configureWrapper
     */
    @Override
    protected void configConfigureWrapper(ConfigureWrapper configureWrapper) {
        // 使用H2数据库文件，app.name留空（表名固定为 jacg_关键字）
        configureWrapper.useEmptyAppNameH2Db();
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

    public void setSkipWriteDb(boolean skipWriteDb) {
        this.skipWriteDb = skipWriteDb;
    }
}
