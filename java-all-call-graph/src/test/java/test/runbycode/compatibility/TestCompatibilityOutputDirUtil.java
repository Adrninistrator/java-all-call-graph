package test.runbycode.compatibility;

import com.adrninistrator.jacg.compatibility.CompatibilityOutputDirUtil;
import org.junit.Assert;
import org.junit.Rule;
import org.junit.Test;
import org.junit.rules.TemporaryFolder;

import java.io.File;

/**
 * 兼容性检查历史结果目录清理测试
 *
 * @author adrninistrator
 * @date 2026/11/9
 */
public class TestCompatibilityOutputDirUtil {

    @Rule
    public TemporaryFolder temporaryFolder = new TemporaryFolder();

    @Test
    public void $test0CleanupOldResultDirs() throws Exception {
        File rootDir = temporaryFolder.newFolder("_jacg_o_jcc");
        // 8 个标准时间戳目录，修改时间依次递增
        for (int i = 1; i <= 8; i++) {
            File dir = new File(rootDir, String.format("_202601%02d-000000.000", i));
            Assert.assertTrue(dir.mkdirs());
            Assert.assertTrue(new File(dir, "1.result.md").createNewFile());
            Assert.assertTrue(dir.setLastModified(1000L * i));
        }
        // 非标准命名目录不参与清理
        File otherDir = new File(rootDir, "test_rbc_20260101-000000.000");
        Assert.assertTrue(otherDir.mkdirs());

        // 当前目录取最老的一个，验证“当前目录始终保留”
        File currentDir = new File(rootDir, "_20260101-000000.000");
        CompatibilityOutputDirUtil.cleanupOldResultDirs(rootDir.getAbsolutePath(), 5, currentDir.getAbsolutePath());

        // 保留最新 5 个 + 当前目录 + 非标准目录
        Assert.assertTrue(currentDir.isDirectory());
        Assert.assertTrue(otherDir.isDirectory());
        for (int i = 4; i <= 8; i++) {
            Assert.assertTrue(new File(rootDir, String.format("_202601%02d-000000.000", i)).isDirectory());
        }
        // 其余标准目录被删除
        Assert.assertFalse(new File(rootDir, "_20260102-000000.000").exists());
        Assert.assertFalse(new File(rootDir, "_20260103-000000.000").exists());
        Assert.assertEquals(7, rootDir.listFiles(File::isDirectory).length);
    }

    @Test
    public void $test1KeepOne() throws Exception {
        File rootDir = temporaryFolder.newFolder("_jacg_o_jcc_2");
        for (int i = 1; i <= 3; i++) {
            File dir = new File(rootDir, String.format("_202601%02d-000000.000", i));
            Assert.assertTrue(dir.mkdirs());
            Assert.assertTrue(dir.setLastModified(1000L * i));
        }
        File currentDir = new File(rootDir, "_20260103-000000.000");
        CompatibilityOutputDirUtil.cleanupOldResultDirs(rootDir.getAbsolutePath(), 1, currentDir.getAbsolutePath());

        Assert.assertEquals(1, rootDir.listFiles(File::isDirectory).length);
        Assert.assertTrue(currentDir.isDirectory());
    }
}