package test.runbycode.compatibility;

import com.adrninistrator.jacg.compatibility.NoiseCategoryEnum;
import com.adrninistrator.jacg.compatibility.runner.CompatAnalysisPackGenerator;
import com.adrninistrator.jacg.compatibility.runner.RunnerJarCompatibilityCheckFast;
import com.adrninistrator.jacg.compatibility.runner.RunnerJarCompatibilityCheckTriage;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.conf.enums.ConfigDbKeyEnum;
import com.adrninistrator.jacg.conf.enums.OtherConfigFileUseListEnum;
import com.adrninistrator.jacg.runner.RunnerWriteDbOnlyClassMode;
import com.adrninistrator.jacg.writer.WriterSupportHeader;
import com.adrninistrator.javacg2.conf.JavaCG2ConfigureWrapper;
import com.adrninistrator.javacg2.conf.enums.JavaCG2OtherConfigFileUseListEnum;
import com.adrninistrator.javacg2.util.JavaCG2FileUtil;
import org.apache.commons.lang3.StringUtils;
import org.junit.Assert;
import org.junit.Test;
import org.junit.runner.RunWith;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import test.runbycode.junit.JUnit4ClassRunnerSortMethod;

import java.io.File;
import java.util.List;

/**
 * 兼容性检查 AI 分析包生成器（CompatAnalysisPackGenerator，并入 Triage Runner）的测试
 * 流程：仅类模式写主库（jar+lib）→ 仅类模式写环境库（仅 lib）→ 合成检查结果文件 → 执行 Triage 生成分析包并校验
 *
 * @author adrninistrator
 * @date 2026/8/16
 */
@RunWith(JUnit4ClassRunnerSortMethod.class)
public class TestCompatAnalysisPack {

    private static final Logger logger = LoggerFactory.getLogger(TestCompatAnalysisPack.class);

    private static final String RUN_JAR_DIR = "jar_output_dir/jar";
    private static final String LIB_DIR = "jar_output_dir/lib";

    // 主库（含项目类与依赖类）
    private static final String MAIN_DB_FILE_PATH = "./build/jacg_h2db_pack_main";
    // 环境库（仅依赖类，模拟目标环境）
    private static final String ENV_DB_FILE_PATH = "./build/jacg_h2db_pack_env";
    // 检查结果目录
    private static final String RESULT_DIR_PATH = "./build/pack_test_result";

    private static final String RESULT_FILE_PATH = RESULT_DIR_PATH + "/1.被引用的不存在的类信息_人工复核.md";

    // 仅类模式写主库（jar+lib）
    @Test
    public void $test0WriteMainDb() {
        writeOnlyClassDb(MAIN_DB_FILE_PATH, RUN_JAR_DIR, LIB_DIR);
    }

    // 仅类模式写环境库（仅 lib）
    @Test
    public void $test1WriteEnvDb() {
        writeOnlyClassDb(ENV_DB_FILE_PATH, LIB_DIR);
    }

    // 合成检查结果文件并执行 Triage 生成分析包
    @Test
    public void $test2GenAnalysisPack() throws Exception {
        Assert.assertTrue("需要先执行 $test0WriteMainDb", new File(MAIN_DB_FILE_PATH + ".mv.db").isFile());
        Assert.assertTrue("需要先执行 $test1WriteEnvDb", new File(ENV_DB_FILE_PATH + ".mv.db").isFile());

        // 合成检查结果文件（与检查流程同一写出组件，保证列格式一致）
        new File(RESULT_DIR_PATH).mkdirs();
        deleteFileIfExists(RESULT_FILE_PATH);
        try (WriterSupportHeader writer = new WriterSupportHeader(RESULT_FILE_PATH, RunnerJarCompatibilityCheckFast.FILE_HEADER)) {
            // 决策单元1：P0|RunnerWriteDb|javax.annotation.security，2 条记录（缺失根包前3段相同才聚为一组；环境库中不存在）
            writer.writeDataInLine("com.adrninistrator.jacg.runner.RunnerWriteDb", "",
                    "com/adrninistrator/jacg/runner/RunnerWriteDb.class", "/repo/run_jacg.jar", "/",
                    "javax.annotation.security.PostConstruct",
                    "com.adrninistrator.jacg.runner.RunnerWriteDb>javax.annotation.security.PostConstruct", "P0");
            writer.writeDataInLine("com.adrninistrator.jacg.runner.RunnerWriteDb", "",
                    "com/adrninistrator/jacg/runner/RunnerWriteDb.class", "/repo/run_jacg.jar", "/",
                    "javax.annotation.security.Resource",
                    "com.adrninistrator.jacg.runner.RunnerWriteDb>javax.annotation.security.Resource", "P0");
            // 决策单元2：P2B|RunnerGenAllGraph4Caller|org.springframework，1 条带条件装配（环境库中 org.springframework 存在）
            writer.writeDataInLine("com.adrninistrator.jacg.runner.RunnerGenAllGraph4Caller",
                    "ConditionalOnClass(com.example.Foo)",
                    "com/adrninistrator/jacg/runner/RunnerGenAllGraph4Caller.class", "/repo/run_jacg.jar", "/",
                    "org.springframework.transaction.PlatformTransactionManager",
                    "com.adrninistrator.jacg.runner.RunnerGenAllGraph4Caller>org.springframework.transaction.PlatformTransactionManager", "P2B");
            // 决策单元3：P2B|RunnerWriteCallGraphFile|kotlin.reflect，1 条（命中噪音规则 JVM语言集成）
            writer.writeDataInLine("com.adrninistrator.jacg.runner.RunnerWriteCallGraphFile", "",
                    "com/adrninistrator/jacg/runner/RunnerWriteCallGraphFile.class", "/repo/lib/spring-core.jar", "/",
                    "kotlin.reflect.KFunction",
                    "com.adrninistrator.jacg.runner.RunnerWriteCallGraphFile>kotlin.reflect.KFunction", "P2B");
            // 链空记录（统计用，不进决策单元）
            writer.writeDataInLine("org.eclipse.jetty.server.Server", "",
                    "org/eclipse/jetty/server/Server.class", "/repo/spring.jar", "/",
                    "org.eclipse.jetty.websocket.WebSocket", "", "P3");
        }

        // 执行 Triage（handleDb=true 后需要主库配置；环境库列表通过配置传入）
        ConfigureWrapper configureWrapper = new ConfigureWrapper();
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_USE_H2, Boolean.TRUE.toString());
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_H2_FILE_PATH, MAIN_DB_FILE_PATH);
        configureWrapper.setOtherConfigList(OtherConfigFileUseListEnum.OCFULE_COMPATIBILITY_OTHER_H2_DB_PATH, ENV_DB_FILE_PATH);

        Assert.assertTrue(new RunnerJarCompatibilityCheckTriage(configureWrapper, RESULT_DIR_PATH).run());

        // 校验分析总览
        File overviewFile = new File(RESULT_DIR_PATH + "/" + CompatAnalysisPackGenerator.OVERVIEW_FILE_NAME);
        Assert.assertTrue("分析总览应生成", overviewFile.isFile());
        // readFile2List 默认忽略 # 开头的行，md 标题会被跳过，指定永不匹配的忽略前缀读取全部行
        String overviewText = StringUtils.join(JavaCG2FileUtil.readFile2List(overviewFile.getAbsolutePath(), "_never_match_prefix_"), "\n");
        Assert.assertTrue(overviewText.contains("分层统计"));
        Assert.assertTrue(overviewText.contains("决策单元"));
        Assert.assertTrue(overviewText.contains("链空≠安全"));

        // 校验决策单元带预取证
        File packFile = new File(RESULT_DIR_PATH + "/" + CompatAnalysisPackGenerator.PACK_FILE_NAME);
        Assert.assertTrue("决策单元带预取证文件应生成", packFile.isFile());
        List<String> packLines = JavaCG2FileUtil.readFile2List(packFile.getAbsolutePath(), "_never_match_prefix_");
        String packText = StringUtils.join(packLines, "\n");
        logger.info("决策单元带预取证文件内容:\n{}", packText);

        // 三个决策单元（P0 与 P2B×2；P3 链空不进决策单元）
        long unitCount = packLines.stream().filter(line -> line.matches("^[0-9]+\t.*")).count();
        Assert.assertEquals("决策单元应为 3 组", 3, unitCount);

        // 环境库存在性：javax.annotation.security 不存在（环境库仅 lib）；org.springframework 存在
        Assert.assertTrue("javax.annotation.security 在环境库应不存在", packText.contains("jacg_h2db_pack_env:不存在(0/"));
        Assert.assertTrue("org.springframework 在环境库应存在", packText.contains("jacg_h2db_pack_env:存在 1/1"));
        // 链节点 jar 归属（run_jacg.jar 结尾标记缺失）
        Assert.assertTrue("链节点 jar 归属应包含 run_jacg.jar", packText.contains("run_jacg.jar"));
        Assert.assertTrue("链节点 jar 归属应有缺失标记", packText.contains(">(缺失)"));
        // 守护判定
        Assert.assertTrue("守护判定应显示条件装配 1/1 条", packText.contains("条件装配 1/1 条"));
        // 明细定位列（缺失根包）
        Assert.assertTrue(packText.contains("javax.annotation.security"));

        // 疑似噪音类别列：kotlin 单元命中 E-JVM语言集成；全条件装配单元为 D-条件装配；P0 单元为空
        Assert.assertTrue("kotlin 单元应标记噪音类别", packText.contains("E-JVM语言集成"));
        Assert.assertTrue("全条件装配单元应预降级", packText.contains("D-条件装配可预期"));

        // 人工确认清单分流：只剩 P0 单元（噪音与全条件装配单元分流到汇总文件）
        List<String> checklistLines = JavaCG2FileUtil.readFile2List(
                RESULT_DIR_PATH + "/" + RunnerJarCompatibilityCheckTriage.HUMAN_CHECKLIST_FILE_NAME, "_never_match_prefix_");
        long checklistDataNum = checklistLines.stream().filter(line -> line.matches("^[0-9]+\t.*")).count();
        Assert.assertEquals("人工确认清单应只剩 1 组（P0 单元）", 1, checklistDataNum);

        // 预降噪与预降级汇总文件：2 组（D-条件装配 + E-JVM语言集成）
        List<String> summaryLines = JavaCG2FileUtil.readFile2List(
                RESULT_DIR_PATH + "/" + RunnerJarCompatibilityCheckTriage.PRE_REDUCED_SUMMARY_FILE_NAME, "_never_match_prefix_");
        long summaryDataNum = summaryLines.stream().filter(line -> line.matches("^[0-9]+\t.*")).count();
        Assert.assertEquals("预降噪与预降级汇总应有 2 组", 2, summaryDataNum);
        String summaryText = StringUtils.join(summaryLines, "\n");
        Assert.assertTrue(summaryText.contains("E-JVM语言集成"));
        Assert.assertTrue(summaryText.contains("D-条件装配可预期"));
    }

    // 噪音类别枚举的硬约束验证（纯内存，无需数据库）
    @Test
    public void $test3NoiseCategoryEnumGuards() {
        // 命中：8 类噪音
        Assert.assertEquals(NoiseCategoryEnum.JVM_LANGUAGE_INTEGRATION,
                NoiseCategoryEnum.match("kotlin.reflect.KFunction", null));
        Assert.assertEquals(NoiseCategoryEnum.COMPILE_TIME_ANNOTATION,
                NoiseCategoryEnum.match("javax.annotation.Nonnull", null));
        Assert.assertEquals(NoiseCategoryEnum.MULTI_DB_VENDOR,
                NoiseCategoryEnum.match("oracle.jdbc.OracleConnection", null));
        // 硬约束1：组织内部包永不命中
        Assert.assertNull("组织内部包永不命中噪音",
                NoiseCategoryEnum.match("cn.example.project.dcn.tools.cache.impl.DcnTransferCacheImpl",
                        java.util.Collections.singletonList("cn.example.")));
        // 硬约束2：JSR-250 永不命中（JDK11 移除的真实风险）
        Assert.assertNull("PostConstruct 永不命中噪音",
                NoiseCategoryEnum.match("javax.annotation.PostConstruct", null));
        Assert.assertNull("Resource 永不命中噪音",
                NoiseCategoryEnum.match("javax.annotation.Resource", null));
        // 硬约束3：javax/jakarta 仅显式清单内可命中（javax.servlet 不在清单 → 不命中）
        Assert.assertNull("javax.servlet 不应命中噪音（迁移真风险）",
                NoiseCategoryEnum.match("javax.servlet.ServletContext", null));
        Assert.assertEquals("javax.money 在可选分支清单内可命中",
                NoiseCategoryEnum.FRAMEWORK_OPTIONAL_BRANCH, NoiseCategoryEnum.match("javax.money.MonetaryAmount", null));
        // 未收录的包不命中
        Assert.assertNull(NoiseCategoryEnum.match("com.example.custom.Missing", null));
    }

    private void writeOnlyClassDb(String dbFilePath, String... jarDirs) {
        Assert.assertTrue("需要先执行 gradlew gen_run_jar", new File(RUN_JAR_DIR).isDirectory());
        deleteFileIfExists(dbFilePath + ".mv.db");
        deleteFileIfExists(dbFilePath + ".trace.db");

        JavaCG2ConfigureWrapper javaCG2ConfigureWrapper = new JavaCG2ConfigureWrapper();
        javaCG2ConfigureWrapper.setOtherConfigList(JavaCG2OtherConfigFileUseListEnum.OCFULE_JAR_DIR, jarDirs);

        ConfigureWrapper configureWrapper = new ConfigureWrapper();
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_H2_FILE_PATH, dbFilePath);

        Assert.assertTrue(new RunnerWriteDbOnlyClassMode(javaCG2ConfigureWrapper, configureWrapper).run());
    }

    private void deleteFileIfExists(String filePath) {
        File file = new File(filePath);
        if (file.exists() && !file.delete()) {
            logger.warn("删除文件失败 {}", file.getAbsolutePath());
        }
    }
}
