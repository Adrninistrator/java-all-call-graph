package test.runbycode.compatibility;

import com.adrninistrator.jacg.compatibility.handler.CompatibilityEvidenceHandler;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.conf.enums.ConfigDbKeyEnum;
import com.adrninistrator.jacg.dboper.DbInitializer;
import com.adrninistrator.jacg.dboper.DbOperWrapper;
import com.adrninistrator.jacg.dto.annotation.BaseAnnotationAttribute;
import com.adrninistrator.jacg.dto.compatibility.ClassJarInfo;
import com.adrninistrator.jacg.runner.RunnerWriteDbOnlyClassMode;
import com.adrninistrator.javacg2.conf.JavaCG2ConfigureWrapper;
import com.adrninistrator.javacg2.conf.enums.JavaCG2OtherConfigFileUseListEnum;
import org.junit.Assert;
import org.junit.Test;
import org.junit.runner.RunWith;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import test.runbycode.junit.JUnit4ClassRunnerSortMethod;

import java.io.File;
import java.util.Arrays;
import java.util.List;
import java.util.Map;

/**
 * 兼容性分析取证查询类（CompatibilityEvidenceHandler）的测试
 * 先以仅类模式解析 gen_run_jar 产物写库，再验证各取证查询方法
 *
 * @author adrninistrator
 * @date 2026/8/11
 */
@RunWith(JUnit4ClassRunnerSortMethod.class)
public class TestCompatibilityEvidenceHandler {

    private static final Logger logger = LoggerFactory.getLogger(TestCompatibilityEvidenceHandler.class);

    // gen_run_jar 生成的产物（先执行 gradlew gen_run_jar）
    private static final String RUN_JAR_DIR = "jar_output_dir/jar";
    private static final String LIB_DIR = "jar_output_dir/lib";

    // 测试用的H2数据库文件路径
    private static final String H2_DB_FILE_PATH = "./build/jacg_h2db_evidence";

    // jacg 自身的类（在 run_jacg.jar 中）
    private static final String JACG_CLASS_NAME = "com.adrninistrator.jacg.runner.RunnerWriteDb";
    // 带 JACGWriteDbHandler 类注解的 jacg 类
    private static final String ANNOTATED_CLASS_NAME = "com.adrninistrator.jacg.handler.writedb.WriteDbHandler4ClassAnnotation";
    private static final String ANNOTATED_CLASS_ANNOTATION = "com.adrninistrator.jacg.common.annotations.JACGWriteDbHandler";

    // 仅类模式解析 gen_run_jar 产物并写库
    @Test
    public void $test0WriteDbOnlyClassMode() {
        Assert.assertTrue("需要先执行 gradlew gen_run_jar", new File(RUN_JAR_DIR).isDirectory());
        Assert.assertTrue("需要先执行 gradlew gen_run_jar", new File(LIB_DIR).isDirectory());
        deleteFileIfExists(H2_DB_FILE_PATH + ".mv.db");
        deleteFileIfExists(H2_DB_FILE_PATH + ".trace.db");

        JavaCG2ConfigureWrapper javaCG2ConfigureWrapper = new JavaCG2ConfigureWrapper();
        javaCG2ConfigureWrapper.setOtherConfigList(JavaCG2OtherConfigFileUseListEnum.OCFULE_JAR_DIR, RUN_JAR_DIR, LIB_DIR);

        ConfigureWrapper configureWrapper = new ConfigureWrapper();
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_H2_FILE_PATH, H2_DB_FILE_PATH);

        Assert.assertTrue(new RunnerWriteDbOnlyClassMode(javaCG2ConfigureWrapper, configureWrapper).run());
    }

    // 验证取证查询方法
    @Test
    public void $test1EvidenceQueries() {
        ConfigureWrapper configureWrapper = new ConfigureWrapper();
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_USE_H2, Boolean.TRUE.toString());
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_H2_FILE_PATH, H2_DB_FILE_PATH);

        try (CompatibilityEvidenceHandler evidenceHandler = new CompatibilityEvidenceHandler(configureWrapper)) {
            // 功能使用面核查：jacg 项目类引用 slf4j（>0），引用不存在的包（=0）
            long usedNum = evidenceHandler.countClassReferences("com.adrninistrator.%", "org.slf4j.%");
            logger.info("功能使用面核查（jacg 引用 slf4j）: {}", usedNum);
            Assert.assertTrue("jacg 类应引用 slf4j", usedNum > 0L);
            Assert.assertEquals(0L, evidenceHandler.countClassReferences("com.adrninistrator.%", "com.notexist.%"));

            // 被引用面统计：ClassInfoHandler 被引用（>0）
            long referencedNum = evidenceHandler.countReferencingClasses("com.adrninistrator.jacg.handler.classes.ClassInfoHandler");
            logger.info("被引用面统计（ClassInfoHandler）: {}", referencedNum);
            Assert.assertTrue("ClassInfoHandler 应被引用", referencedNum > 0L);
            Assert.assertEquals(0L, evidenceHandler.countReferencingClasses("com.notexist.NoSuchClass"));

            // 类的jar归属：完整类名与唯一类名均可
            List<ClassJarInfo> jarInfoList = evidenceHandler.queryClassJarInfoList(Arrays.asList(JACG_CLASS_NAME, "RunnerWriteDb"));
            Assert.assertEquals(2, jarInfoList.size());
            for (ClassJarInfo classJarInfo : jarInfoList) {
                logger.info("jar归属: {} -> {}", classJarInfo.getClassName(), classJarInfo.getJarFileName());
                Assert.assertEquals("run_jacg.jar", classJarInfo.getJarFileName());
            }

            // 按类查注解：带 JACGWriteDbHandler 注解的类
            Map<String, Map<String, BaseAnnotationAttribute>> annotationMap = evidenceHandler.queryClassAnnotationMap(ANNOTATED_CLASS_NAME);
            Assert.assertTrue("应查到类注解 " + ANNOTATED_CLASS_ANNOTATION, annotationMap.containsKey(ANNOTATED_CLASS_ANNOTATION));
            Assert.assertTrue(evidenceHandler.checkClassHasAnnotationLike(ANNOTATED_CLASS_NAME, "JACGWriteDbHandler"));
            Assert.assertFalse(evidenceHandler.checkClassHasAnnotationLike(JACG_CLASS_NAME, "ConditionalOnClass"));

            // 类存在性
            Assert.assertTrue(evidenceHandler.checkClassExists(JACG_CLASS_NAME));
            Assert.assertFalse(evidenceHandler.checkClassExists("com.notexist.NoSuchClass"));

            // 替代/新版反查
            List<String> runnerClasses = evidenceHandler.queryClassNamesLike("com.adrninistrator.jacg.runner.Runner%");
            Assert.assertFalse(runnerClasses.isEmpty());
            logger.info("类名反查（Runner%%）数量: {}，示例: {}", runnerClasses.size(), runnerClasses.get(0));
            Assert.assertTrue(evidenceHandler.queryClassNamesLike("com.notexist.%").isEmpty());
        }
    }

    // 验证守护判定逻辑抽公用后的等价性（原 BaseCompatibilityCheckHandler 路径 vs AnnotationHandler 公用路径）
    @Test
    public void $test2ConditionalOnClassEquivalence() {
        ConfigureWrapper configureWrapper = new ConfigureWrapper();
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_USE_H2, Boolean.TRUE.toString());
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_H2_FILE_PATH, H2_DB_FILE_PATH);

        try (CompatibilityEvidenceHandler evidenceHandler = new CompatibilityEvidenceHandler(configureWrapper);
             TestableCompatibilityCheckHandler baseCheckHandler = new TestableCompatibilityCheckHandler(
                     DbInitializer.genDbOperWrapper(configureWrapper, false, true, this))) {
            String[] testClasses = {JACG_CLASS_NAME, ANNOTATED_CLASS_NAME, "com.alibaba.druid.pool.DruidDataSource", "com.notexist.NoSuchClass"};
            for (String className : testClasses) {
                // 原路径（基类 protected 委托）与新公用路径（AnnotationHandler）结果应逐字节一致
                Assert.assertEquals("守护判定结果应一致 " + className,
                        baseCheckHandler.callQueryConditionalOnClassValueStr(className),
                        evidenceHandler.queryConditionalOnClassValueStr(className));
                Assert.assertEquals("守护判定列表应一致 " + className,
                        baseCheckHandler.callQueryConditionalOnClassValueList(className),
                        evidenceHandler.queryConditionalOnClassValueList(className));
            }
            // 测试库无 spring-boot（@ConditionalOnClass 为 spring-boot 注解），结果应为空
            Assert.assertEquals("", evidenceHandler.queryConditionalOnClassValueStr(JACG_CLASS_NAME));
            Assert.assertTrue(evidenceHandler.queryConditionalOnClassValueList(JACG_CLASS_NAME).isEmpty());
        }
    }

    // 用于验证等价性的最小子类（暴露基类的 protected 守护判定方法）
    private static class TestableCompatibilityCheckHandler extends com.adrninistrator.jacg.compatibility.handler.BaseCompatibilityCheckHandler {
        private TestableCompatibilityCheckHandler(DbOperWrapper dbOperWrapper) {
            super(dbOperWrapper);
        }

        private String callQueryConditionalOnClassValueStr(String className) {
            return queryConditionalOnClassValueStr(className);
        }

        private java.util.List<String> callQueryConditionalOnClassValueList(String className) {
            return queryConditionalOnClassValueList(className);
        }
    }

    private void deleteFileIfExists(String filePath) {
        File file = new File(filePath);
        if (file.exists() && !file.delete()) {
            logger.warn("删除文件失败 {}", file.getAbsolutePath());
        }
    }
}
