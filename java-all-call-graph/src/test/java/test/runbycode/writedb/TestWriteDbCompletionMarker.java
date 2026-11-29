package test.runbycode.writedb;

import com.adrninistrator.jacg.conf.enums.ConfigDbKeyEnum;
import com.adrninistrator.jacg.conf.enums.ConfigKeyEnum;
import com.adrninistrator.jacg.runner.RunnerWriteDb;
import org.junit.Assert;
import org.junit.Test;
import org.junit.runner.RunWith;
import test.runbycode.base.TestRunByCodeBase;
import test.runbycode.junit.JUnit4ClassRunnerSortMethod;

import java.io.File;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;

/**
 * 写库完成标记验证（2026-11-07）
 * 背景：skip=true 时原实现只校验 jar_info 与文件 HASH，无法识别“上次写库中断留下的半成品库”；
 * 本次增加 .write_in_progress/.write_complete 标记，进行中标记存在时禁止跳过写库。
 * <p>
 * 验证：
 * 1. 写库成功后存在 .write_complete，不存在 .write_in_progress
 * 2. 手工构造 .write_in_progress 模拟上次中断后，即使 jar 未变化且 skip=true，也必须重新写库
 * 3. 重新写库成功后删除 .write_in_progress，并更新 .write_complete
 *
 * @author adrninistrator
 * @date 2026/11/7
 */
@RunWith(JUnit4ClassRunnerSortMethod.class)
public class TestWriteDbCompletionMarker extends TestRunByCodeBase {

    @Test
    public void $test0CompletionMarker() throws Exception {
        // 强制全量写库一次，作为正常完成状态的基线
        commonWriteDbForce();

        String h2DbFilePath = configureWrapper.getMainConfig(ConfigDbKeyEnum.CDKE_DB_H2_FILE_PATH);
        File h2DbFile = new File(h2DbFilePath + ".mv.db");
        Assert.assertTrue("H2数据库文件应存在 " + h2DbFile.getAbsolutePath(), h2DbFile.isFile());

        File completeMarker = new File(h2DbFile.getAbsolutePath() + ".write_complete");
        File inProgressMarker = new File(h2DbFile.getAbsolutePath() + ".write_in_progress");
        Assert.assertTrue("写库成功后应存在完成标记 " + completeMarker.getAbsolutePath(), completeMarker.isFile());
        Assert.assertFalse("写库成功后不应存在进行中标记 " + inProgressMarker.getAbsolutePath(), inProgressMarker.exists());

        // 模拟上次写库中断：留下进行中标记；此时 jar 未变化也不能跳过写库
        Files.write(inProgressMarker.toPath(), "simulate interrupted write".getBytes(StandardCharsets.UTF_8));
        long beforeRun = System.currentTimeMillis();

        configureWrapper.setMainConfig(ConfigKeyEnum.CKE_SKIP_WRITE_DB_WHEN_JAR_NOT_MODIFIED, Boolean.TRUE.toString());
        RunnerWriteDb runnerWriteDb = new RunnerWriteDb(javaCG2ConfigureWrapper, configureWrapper);
        Assert.assertTrue("存在进行中标记时应重新写库并执行成功", runnerWriteDb.run());

        Assert.assertFalse("重新写库成功后应删除进行中标记 " + inProgressMarker.getAbsolutePath(), inProgressMarker.exists());
        Assert.assertTrue("重新写库成功后应存在完成标记 " + completeMarker.getAbsolutePath(), completeMarker.isFile());
        Assert.assertTrue("完成标记应被本次写库更新", completeMarker.lastModified() >= beforeRun);
    }
}