package test.runbycode.compatibility.check;

import com.adrninistrator.jacg.common.JACGConstants;
import com.adrninistrator.jacg.compatibility.runner.RunnerJarCompatibilityCheck;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.conf.enums.ConfigDbKeyEnum;
import com.adrninistrator.jacg.conf.enums.ConfigKeyEnum;
import com.adrninistrator.jacg.runner.RunnerWriteDb;
import org.junit.Assert;
import org.junit.Test;
import test.runbycode.base.TestRunByCodeBase;
import test.runbycode.config.TestConfigGenerator;

/**
 * @author adrninistrator
 * @date 2025/9/30
 * @description:
 */
public class TestRunnerJarCompatibilityCheck extends TestRunByCodeBase {

    @Test
    public void test() {
        /*
            兼容性检查统一使用固定表名（app.name / db.table.suffix 清空，compat 表名守卫），
            不能复用常规测试库（app.name=test_rbc）的配置与库：
            同一个 ConfigureWrapper 在 AbstractRunner 中第二次使用时会因数据库信息不一致抛
            “当前配置类已有的数据库信息与新指定的不同”。
            因此使用独立的 ConfigureWrapper 与独立 H2 文件，先用同一配置写库再检查。
         */
        ConfigureWrapper compatConfigureWrapper = TestConfigGenerator.genConfigureWrapper();
        compatConfigureWrapper.useEmptyAppNameH2Db();
        compatConfigureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_H2_FILE_PATH,
                TestConfigGenerator.H2_DB_PATH_PREFIX + "_compat" + JACGConstants.H2_FILE_EXT);
        compatConfigureWrapper.setMainConfig(ConfigKeyEnum.CKE_SKIP_WRITE_DB_WHEN_JAR_NOT_MODIFIED, Boolean.FALSE.toString());

        Assert.assertTrue("兼容性检查用库写入失败",
                new RunnerWriteDb(javaCG2ConfigureWrapper, compatConfigureWrapper).run());

        RunnerJarCompatibilityCheck runnerJarCompatibilityCheck = new RunnerJarCompatibilityCheck(compatConfigureWrapper);
        Assert.assertTrue(runnerJarCompatibilityCheck.run());
    }
}