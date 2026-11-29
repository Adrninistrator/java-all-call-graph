package test.runbycode.compatibility;

import com.adrninistrator.jacg.compatibility.runner.RunnerGenFocusedMethodDb;
import com.adrninistrator.jacg.compatibility.runner.RunnerJarCompatibilityCheckFast;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.conf.enums.ConfigDbKeyEnum;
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
 * focused小库jar推导的"应用引用方扩展"（12 文^ §5 功能c）的测试
 *
 * 场景：链顶为lib类（commons-codec的DigestUtils），run_jacg.jar中的应用类（JACGUtil）引用它（不在链上）——
 *      应用jar应被纳入focused小库并标注"应用引用方"理由
 *
 * 流程：仅类模式写主库（jar+lib）→ 合成检查结果文件（链顶为lib类）→ 执行focused深挖 → 校验jar推导依据
 *
 * @author adrninistrator
 * @date 2026/9/14
 */
@RunWith(JUnit4ClassRunnerSortMethod.class)
public class TestChooseJarPathListAppRef {

    private static final Logger logger = LoggerFactory.getLogger(TestChooseJarPathListAppRef.class);

    private static final String RUN_JAR_DIR = "jar_output_dir/jar";
    private static final String LIB_DIR = "jar_output_dir/lib";

    // 主库（含项目类与依赖类）
    private static final String MAIN_DB_FILE_PATH = "./build/jacg_h2db_appref_test";
    // 检查结果目录
    private static final String RESULT_DIR_PATH = "./build/appref_test_result";
    private static final String REVIEW_FILE_PATH = RESULT_DIR_PATH + "/1.被引用的不存在的类信息_人工复核.md";

    // 决策单^^（链顶为lib类DigestUtils，缺失类为虚构类）
    private static final String UNIT_KEY = "P2B|org.apache.commons.codec.digest.DigestUtils|com.fake.missing";

    // 仅类模式写主库（jar+lib）
    @Test
    public void $test0WriteMainDb() {
        writeOnlyClassDb(MAIN_DB_FILE_PATH, RUN_JAR_DIR, LIB_DIR);
    }

    // 合成检查结果文件并执行focused深挖，校验应用jar被纳入
    @Test
    public void $test1GenFocusedDbWithAppRef() throws Exception {
        Assert.assertTrue("需要先执行 $test0WriteMainDb", new File(MAIN_DB_FILE_PATH + ".mv.db").isFile());

        // 合成检查结果文件：链顶为lib类（DigestUtils），缺失类com.fake.missing.MissingUtil
        new File(RESULT_DIR_PATH).mkdirs();
        deleteFileIfExists(REVIEW_FILE_PATH);
        try (WriterSupportHeader writer = new WriterSupportHeader(REVIEW_FILE_PATH, RunnerJarCompatibilityCheckFast.FILE_HEADER)) {
            writer.writeDataInLine("org.apache.commons.codec.digest.DigestUtils", "",
                    "org/apache/commons/codec/digest/DigestUtils.class", "/repo/commons-codec.jar", "/",
                    "com.fake.missing.MissingUtil",
                    "org.apache.commons.codec.digest.DigestUtils>com.fake.missing.MissingUtil", "P2B");
        }

        // 执行focused深挖（单单^^）
        ConfigureWrapper configureWrapper = new ConfigureWrapper();
        configureWrapper.useEmptyAppNameH2Db();
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_H2_FILE_PATH, MAIN_DB_FILE_PATH);
        RunnerGenFocusedMethodDb focusedRunner = new RunnerGenFocusedMethodDb(configureWrapper, RESULT_DIR_PATH, UNIT_KEY);
        Assert.assertTrue(focusedRunner.run());

        // 校验报告：应用jar（run_jacg.jar）被纳入且带"应用引用方"理由
        String reportFilePath = RESULT_DIR_PATH + File.separator + RunnerGenFocusedMethodDb.FOCUSED_DB_REPORT_FILE_NAME;
        File reportFile = new File(reportFilePath);
        Assert.assertTrue("focused报告应生成", reportFile.isFile());
        List<String> reportLines = JavaCG2FileUtil.readFile2List(reportFilePath, "_never_match_prefix_");
        String reportText = StringUtils.join(reportLines, "\n");
        logger.info("focused报告内容:\n{}", reportText);

        // 链节点jar（commons-codec）按既有规则纳入
        Assert.assertTrue("应包含链节点jar（commons-codec）", reportText.contains("commons-codec"));
        // 功能c：应用引用方扩展——JACGUtil（应用类）引用DigestUtils（链节点），run_jacg.jar被纳入并标注理由
        Assert.assertTrue("应用jar（run_jacg.jar）应被纳入", reportText.contains("run_jacg.jar"));
        Assert.assertTrue("应标注应用引用方理由", reportText.contains("应用引用方"));
        Assert.assertTrue("应用引用方理由应包含引用方信息", reportText.contains("org.apache.commons.codec.digest.DigestUtils"));

        // 可达性判定（集^^）：缺失类为虚构类，使用点未查到 → INCONCLUSIVE（验证判定环节正常执行且不阻断）
        Assert.assertTrue("应包含可达性判定节", reportText.contains("判定耗时"));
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
