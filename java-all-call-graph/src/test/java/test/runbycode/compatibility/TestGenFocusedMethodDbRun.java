package test.runbycode.compatibility;

import com.adrninistrator.jacg.compatibility.runner.RunnerGenFocusedMethodDb;
import com.adrninistrator.jacg.compatibility.runner.RunnerJarCompatibilityCheckFast;
import com.adrninistrator.jacg.compatibility.runner.RunnerJarCompatibilityCheckTriage;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.conf.enums.ConfigDbKeyEnum;
import com.adrninistrator.jacg.conf.enums.OtherConfigFileUseListEnum;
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

/**
 * focused方法级小库（RunnerGenFocusedMethodDb）的测试
 * 以 gen_run_jar 产物（jar+lib）为对象：仅类模式写主库 → 快速模式检查 → Triage → 对真实决策单元生成方法级小库并校验
 *
 * @author adrninistrator
 * @date 2026/8/28
 */
@RunWith(JUnit4ClassRunnerSortMethod.class)
public class TestGenFocusedMethodDbRun {

    private static final Logger logger = LoggerFactory.getLogger(TestGenFocusedMethodDbRun.class);

    private static final String RUN_JAR_DIR = "jar_output_dir/jar";
    private static final String LIB_DIR = "jar_output_dir/lib";

    private static final String MAIN_DB_FILE_PATH = "./build/jacg_h2db_focused_run_main";
    private static final String ENV_DB_FILE_PATH = "./build/jacg_h2db_focused_run_env";

    // 检查结果目录（测试中生成）
    private static String resultDirPath;

    // 仅类模式写主库（jar+lib）
    @Test
    public void $test0WriteMainDb() {
        Assert.assertTrue("需要先执行 gradlew gen_run_jar", new File(RUN_JAR_DIR).isDirectory());
        deleteFileIfExists(MAIN_DB_FILE_PATH + ".mv.db");
        deleteFileIfExists(ENV_DB_FILE_PATH + ".mv.db");

        JavaCG2ConfigureWrapper javaCG2ConfigureWrapper = new JavaCG2ConfigureWrapper();
        javaCG2ConfigureWrapper.setOtherConfigList(JavaCG2OtherConfigFileUseListEnum.OCFULE_JAR_DIR, RUN_JAR_DIR, LIB_DIR);
        ConfigureWrapper configureWrapper = new ConfigureWrapper();
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_H2_FILE_PATH, MAIN_DB_FILE_PATH);
        Assert.assertTrue(new RunnerWriteDbOnlyClassMode(javaCG2ConfigureWrapper, configureWrapper).run());
    }

    // 快速模式检查 + Triage（生成结果目录与分析包）
    @Test
    public void $test1CheckAndTriage() {
        Assert.assertTrue("需要先执行 $test0WriteMainDb", new File(MAIN_DB_FILE_PATH + ".mv.db").isFile());

        JavaCG2ConfigureWrapper javaCG2ConfigureWrapper = new JavaCG2ConfigureWrapper();
        javaCG2ConfigureWrapper.setOtherConfigList(JavaCG2OtherConfigFileUseListEnum.OCFULE_JAR_DIR, RUN_JAR_DIR, LIB_DIR);

        ConfigureWrapper configureWrapper = new ConfigureWrapper();
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_USE_H2, Boolean.TRUE.toString());
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_H2_FILE_PATH, MAIN_DB_FILE_PATH);
        // 组织内部包前缀（jacg自身类作为项目类）
        configureWrapper.setOtherConfigList(OtherConfigFileUseListEnum.OCFULE_COMPATIBILITY_ORGANIZATION_PACKAGE_PREFIX, "com.adrninistrator.");

        Assert.assertTrue(new RunnerJarCompatibilityCheckFast(javaCG2ConfigureWrapper, configureWrapper).run());

        // 记录检查结果目录：按修改时间取最新、且目录内含"1.被引用的不存在的类信息"文件（即本测试的fast检查输出）
        File jccDir = new File("_jacg_o_jcc");
        File[] resultDirs = jccDir.listFiles((dir, name) -> dir.isDirectory()
                && new File(dir, name + File.separator + "1.被引用的不存在的类信息_全量.md").isFile());
        Assert.assertNotNull(resultDirs);
        Assert.assertTrue(resultDirs.length > 0);
        File latestResultDir = null;
        for (File resultDir : resultDirs) {
            if (latestResultDir == null || resultDir.lastModified() > latestResultDir.lastModified()) {
                latestResultDir = resultDir;
            }
        }
        resultDirPath = latestResultDir.getAbsolutePath();
        logger.info("检查结果目录 {}", resultDirPath);

        Assert.assertTrue(new RunnerJarCompatibilityCheckTriage(configureWrapper, resultDirPath).run());
    }

    // 对真实决策单元生成方法级小库并校验
    @Test
    public void $test2GenFocusedDb() {
        Assert.assertNotNull("需要先执行 $test1CheckAndTriage", resultDirPath);

        // 从决策单元带预取证文件取第一个链非空单元（P2B 的 jacg 自身单元，如 neo4j 或 spring-data）
        File packFile = new File(resultDirPath + "/2.决策单元_带预取证.md");
        Assert.assertTrue(packFile.isFile());
        String unitKey = null;
        // 按表头动态定位关键列下标（分析包新增"入口类归属"列后固定下标会错位）
        int priorityIdx = -1;
        int entryClassIdx = -1;
        int missingRootIdx = -1;
        try {
            for (String line : java.nio.file.Files.readAllLines(packFile.toPath())) {
                String[] columns = line.split("\t");
                if (priorityIdx < 0) {
                    java.util.List<String> headerList = java.util.Arrays.asList(columns);
                    priorityIdx = headerList.indexOf("优先级");
                    entryClassIdx = headerList.indexOf("顶层入口类");
                    missingRootIdx = headerList.indexOf("缺失根包");
                    if (priorityIdx < 0 || entryClassIdx < 0 || missingRootIdx < 0) {
                        break;
                    }
                    continue;
                }
                if (columns.length > missingRootIdx && columns[priorityIdx].matches("P[0-2]B?") && !columns[entryClassIdx].isEmpty()) {
                    // 组装 unitKey：优先级|顶层入口类|缺失根包
                    unitKey = columns[priorityIdx] + "|" + columns[entryClassIdx] + "|" + columns[missingRootIdx];
                    break;
                }
            }
        } catch (Exception e) {
            logger.error("读取决策单元文件失败 ", e);
        }
        Assert.assertNotNull("应能从决策单元文件取到一个单元", unitKey);
        logger.info("测试使用的决策单元 {}", unitKey);

        ConfigureWrapper configureWrapper = new ConfigureWrapper();
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_USE_H2, Boolean.TRUE.toString());
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_H2_FILE_PATH, MAIN_DB_FILE_PATH);

        RunnerGenFocusedMethodDb runner = new RunnerGenFocusedMethodDb(configureWrapper, resultDirPath, unitKey);
        Assert.assertTrue("focused小库生成应成功", runner.run());

        // 校验产物
        String focusedDbFilePath = runner.getFocusedDbFilePath();
        Assert.assertTrue("方法级小库H2文件应生成", new File(focusedDbFilePath + ".mv.db").isFile());
        File reportFile = new File(resultDirPath + "/" + RunnerGenFocusedMethodDb.FOCUSED_DB_REPORT_FILE_NAME);
        Assert.assertTrue("小库报告应生成", reportFile.isFile());
        try {
            String reportText = String.join("\n", java.nio.file.Files.readAllLines(reportFile.toPath()));
            Assert.assertTrue("报告应含推导jar清单", reportText.contains("## 1. 推导的jar"));
            Assert.assertTrue("报告应含链完整性校验", reportText.contains("## 2. 链完整性校验"));
            Assert.assertTrue("报告应含项目类引用面", reportText.contains("## 3. 项目类引用面"));
            Assert.assertTrue("报告应含建议查询入口", reportText.contains("## 4. 建议查询入口"));
            // 可执行SQL：应含可直接复制执行的查询语句
            Assert.assertTrue("报告应含可执行SQL", reportText.contains("select call_id, caller_full_method, callee_full_method from jacg_method_call"));
            logger.info("focused小库报告内容:\n{}", reportText);
        } catch (Exception e) {
            logger.error("读取报告失败 ", e);
            Assert.fail();
        }
    }

    private void deleteFileIfExists(String filePath) {
        File file = new File(filePath);
        if (file.exists() && !file.delete()) {
            logger.warn("删除文件失败 {}", file.getAbsolutePath());
        }
    }
}
