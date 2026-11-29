package test.runbycode.compatibility;

import com.adrninistrator.jacg.compatibility.JarKindEnum;
import com.adrninistrator.jacg.compatibility.handler.CompatibilityEvidenceHandler;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.conf.enums.ConfigDbKeyEnum;
import com.adrninistrator.jacg.dboper.DbInitializer;
import com.adrninistrator.jacg.dboper.DbOperWrapper;
import com.adrninistrator.jacg.runner.RunnerWriteDbOnlyClassMode;
import com.adrninistrator.jacg.util.JACGUtil;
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
import java.util.Map;

/**
 * jar归属判定（JarKindEnum / JACGUtil.judgeJarKind / CompatibilityEvidenceHandler.queryClassJarKindList）的测试
 * 对应 12 文档 §3（功能b：入口类身份标注）的公用基础
 *
 * @author adrninistrator
 * @date 2026/9/14
 */
@RunWith(JUnit4ClassRunnerSortMethod.class)
public class TestJarKindJudge {

    private static final Logger logger = LoggerFactory.getLogger(TestJarKindJudge.class);

    private static final String RUN_JAR_DIR = "jar_output_dir/jar";
    private static final String LIB_DIR = "jar_output_dir/lib";

    // 主库（含项目类与依赖类）
    private static final String MAIN_DB_FILE_PATH = "./build/jacg_h2db_jarkind_test";

    // judgeJarKind 静态路径判定的全覆盖（纯内存，无需数据库）
    @Test
    public void $test0JudgeJarKind() {
        // 应^jar：路径不含/lib/
        Assert.assertEquals(JarKindEnum.APP_JAR, JACGUtil.judgeJarKind("D:/test/apps/project.jar"));
        Assert.assertEquals(JarKindEnum.APP_JAR, JACGUtil.judgeJarKind("D:\\test\\apps\\project.jar"));
        Assert.assertEquals(JarKindEnum.APP_JAR, JACGUtil.judgeJarKind("D:\\x\\y.jar"));
        // lib jar：归一化后包含/lib/（两种分隔符）
        Assert.assertEquals(JarKindEnum.LIB_JAR, JACGUtil.judgeJarKind("D:/test/lib/spring-core.jar"));
        Assert.assertEquals(JarKindEnum.LIB_JAR, JACGUtil.judgeJarKind("D:\\test\\lib\\spring-core.jar"));
        Assert.assertEquals(JarKindEnum.LIB_JAR, JACGUtil.judgeJarKind("D:/test/x/lib/inner/../y.jar"));
        // 路径为空：返回APP_JAR（与 chooseProjectJarNumSet 跳过空路径不同：本方法需返回确定枚举值）
        Assert.assertEquals(JarKindEnum.APP_JAR, JACGUtil.judgeJarKind(null));
        Assert.assertEquals(JarKindEnum.APP_JAR, JACGUtil.judgeJarKind(""));
        Assert.assertEquals(JarKindEnum.APP_JAR, JACGUtil.judgeJarKind(" "));
        logger.info("judgeJarKind 静态判定验证通过");
    }

    // 仅类模式写主库（jar+lib），供 queryClassJarKindList 使用
    @Test
    public void $test1WriteMainDb() {
        writeOnlyClassDb(MAIN_DB_FILE_PATH, RUN_JAR_DIR, LIB_DIR);
    }

    // queryClassJarKindList：批量查询类的jar归属（应用jar/lib jar/未知）
    @Test
    public void $test2QueryClassJarKindList() {
        Assert.assertTrue("需要先执行 $test1WriteMainDb", new File(MAIN_DB_FILE_PATH + ".mv.db").isFile());

        // 与生产代码一致：先创建DbOperWrapper再构造Handler（CompatAnalysisPackGenerator 同模式）
        ConfigureWrapper configureWrapper = new ConfigureWrapper();
        configureWrapper.useEmptyAppNameH2Db();
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_H2_FILE_PATH, MAIN_DB_FILE_PATH);
        DbOperWrapper dbOperWrapper = DbInitializer.genDbOperWrapper(configureWrapper, false, true, this);
        CompatibilityEvidenceHandler evidenceHandler = new CompatibilityEvidenceHandler(dbOperWrapper);

        Map<String, JarKindEnum> kindMap = evidenceHandler.queryClassJarKindList(Arrays.asList(
                // run_jacg.jar 中的类（jar路径不含/lib/）
                "com.adrninistrator.jacg.util.JACGUtil",
                // lib 中的类
                "org.apache.commons.codec.digest.DigestUtils",
                // 唯一类名不重复的简单名入参（run_jacg.jar中唯一）
                "JACGUtil",
                // 不存在的类
                "com.not.exist.Foo"));
        logger.info("queryClassJarKindList 结果 {}", kindMap);

        Assert.assertEquals(JarKindEnum.APP_JAR, kindMap.get("com.adrninistrator.jacg.util.JACGUtil"));
        Assert.assertEquals(JarKindEnum.LIB_JAR, kindMap.get("org.apache.commons.codec.digest.DigestUtils"));
        // 唯一类名不重复时简单名入参可命中（唯一类名重复时需用完整类名查询——JACG唯一类名约定）
        Assert.assertEquals(JarKindEnum.APP_JAR, kindMap.get("JACGUtil"));
        Assert.assertEquals(JarKindEnum.UNKNOWN, kindMap.get("com.not.exist.Foo"));

        // 空列表入参不异常
        Assert.assertTrue(evidenceHandler.queryClassJarKindList(Arrays.asList()).isEmpty());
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
