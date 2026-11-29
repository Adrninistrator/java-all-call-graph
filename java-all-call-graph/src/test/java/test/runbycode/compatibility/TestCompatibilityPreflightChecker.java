package test.runbycode.compatibility;

import com.adrninistrator.jacg.compatibility.handler.CompatibilityPreflightChecker;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.conf.enums.ConfigDbKeyEnum;
import com.adrninistrator.jacg.conf.enums.OtherConfigFileUseListEnum;
import com.adrninistrator.jacg.dto.compatibility.CompatPreflightCheckItem;
import com.adrninistrator.jacg.el.enums.ElConfigEnum;
import com.adrninistrator.javacg2.conf.JavaCG2ConfigureWrapper;
import com.adrninistrator.javacg2.conf.enums.JavaCG2OtherConfigFileUseListEnum;
import org.junit.Assert;
import org.junit.Test;
import org.junit.runner.RunWith;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import test.runbycode.junit.JUnit4ClassRunnerSortMethod;

import java.io.File;
import java.io.IOException;
import java.nio.channels.FileChannel;
import java.nio.channels.FileLock;
import java.nio.file.Files;
import java.nio.file.StandardOpenOption;
import java.util.List;
import java.util.Set;
import java.util.stream.Collectors;

/**
 * 兼容性检查执行前体检器（CompatibilityPreflightChecker）的测试
 *
 * @author adrninistrator
 * @date 2026/8/16
 */
@RunWith(JUnit4ClassRunnerSortMethod.class)
public class TestCompatibilityPreflightChecker {

    private static final Logger logger = LoggerFactory.getLogger(TestCompatibilityPreflightChecker.class);

    private static final String ENV_DUMMY_FILE_PATH = "./build/preflight_env_dummy.mv.db";
    private static final String LOCKED_DB_FILE_PATH = "./build/preflight_locked.mv.db";

    // 良好配置：应全部 PASS
    @Test
    public void $test1GoodConfig() throws IOException {
        Assert.assertTrue("需要先执行 gradlew gen_run_jar", new File("jar_output_dir/jar").isDirectory());
        Assert.assertTrue(new File(ENV_DUMMY_FILE_PATH).createNewFile() || new File(ENV_DUMMY_FILE_PATH).isFile());

        JavaCG2ConfigureWrapper javaCG2ConfigureWrapper = new JavaCG2ConfigureWrapper();
        javaCG2ConfigureWrapper.setOtherConfigList(JavaCG2OtherConfigFileUseListEnum.OCFULE_JAR_DIR,
                "jar_output_dir/jar", "jar_output_dir/lib");

        ConfigureWrapper configureWrapper = new ConfigureWrapper();
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_USE_H2, Boolean.TRUE.toString());
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_H2_FILE_PATH, "./build/jacg_h2db_preflight_not_exist");
        configureWrapper.setOtherConfigList(OtherConfigFileUseListEnum.OCFULE_COMPATIBILITY_OTHER_H2_DB_PATH, ENV_DUMMY_FILE_PATH);

        List<CompatPreflightCheckItem> itemList = new CompatibilityPreflightChecker(javaCG2ConfigureWrapper, configureWrapper).check();
        for (CompatPreflightCheckItem item : itemList) {
            logger.info("{}", item);
            Assert.assertNotEquals("良好配置不应有 FAIL 项: " + item, CompatPreflightCheckItem.StatusEnum.FAIL, item.getStatus());
        }
        Assert.assertTrue(CompatibilityPreflightChecker.isAllPass(itemList));
    }

    // 错误配置：jar_dir 不存在、环境库不存在、focus EL 误配、H2 锁占用
    @Test
    public void $test2BadConfig() throws IOException {
        JavaCG2ConfigureWrapper javaCG2ConfigureWrapper = new JavaCG2ConfigureWrapper();
        javaCG2ConfigureWrapper.setOtherConfigList(JavaCG2OtherConfigFileUseListEnum.OCFULE_JAR_DIR, "./not_exist_jar_dir");

        ConfigureWrapper configureWrapper = new ConfigureWrapper();
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_USE_H2, Boolean.TRUE.toString());
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_H2_FILE_PATH, "./build/preflight_locked");
        configureWrapper.setOtherConfigList(OtherConfigFileUseListEnum.OCFULE_COMPATIBILITY_OTHER_H2_DB_PATH, "./build/not_exist_env_db");
        // 配置 focus 表达式（全量分析时不应配置）
        configureWrapper.setElConfigText(ElConfigEnum.ECE_COMPATIBILITY_CHECK_FOCUS_CLASS_REFERENCE, "1==1");

        // 在当前 JVM 内锁住 H2 文件，模拟锁占用
        Assert.assertTrue(new File(LOCKED_DB_FILE_PATH).createNewFile() || new File(LOCKED_DB_FILE_PATH).isFile());
        try (FileChannel fileChannel = FileChannel.open(new File(LOCKED_DB_FILE_PATH).toPath(), StandardOpenOption.WRITE);
             FileLock ignored = fileChannel.tryLock()) {
            Assert.assertNotNull(ignored);

            List<CompatPreflightCheckItem> itemList = new CompatibilityPreflightChecker(javaCG2ConfigureWrapper, configureWrapper).check();
            for (CompatPreflightCheckItem item : itemList) {
                logger.info("{}", item);
            }
            Assert.assertFalse(CompatibilityPreflightChecker.isAllPass(itemList));
            Assert.assertEquals(CompatPreflightCheckItem.StatusEnum.FAIL, chooseStatus(itemList, "jar_dir 路径与 jar 计数"));
            Assert.assertEquals(CompatPreflightCheckItem.StatusEnum.FAIL, chooseStatus(itemList, "主库 H2 文件锁"));
            Assert.assertEquals(CompatPreflightCheckItem.StatusEnum.FAIL, chooseStatus(itemList, "环境库可达性 ./build/not_exist_env_db"));
            Assert.assertEquals(CompatPreflightCheckItem.StatusEnum.WARN, chooseStatus(itemList, "focus EL 配置"));
            Assert.assertEquals(CompatPreflightCheckItem.StatusEnum.PASS, chooseStatus(itemList, "工具能力类探测"));
        } finally {
            // 清理锁定文件
            deleteFileIfExists(LOCKED_DB_FILE_PATH);
        }
    }

    // 内嵌容器与独立容器库的假阴性组合
    @Test
    public void $test3EmbeddedContainerMismatch() throws IOException {
        // 构造含 tomcat-embed 的 jar 目录
        String embedJarDir = "./build/preflight_embed_jars";
        Assert.assertTrue(new File(embedJarDir).mkdirs() || new File(embedJarDir).isDirectory());
        Assert.assertTrue(new File(embedJarDir + "/tomcat-embed-core-9.0.1.jar").createNewFile());

        JavaCG2ConfigureWrapper javaCG2ConfigureWrapper = new JavaCG2ConfigureWrapper();
        javaCG2ConfigureWrapper.setOtherConfigList(JavaCG2OtherConfigFileUseListEnum.OCFULE_JAR_DIR, embedJarDir);

        ConfigureWrapper configureWrapper = new ConfigureWrapper();
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_USE_H2, Boolean.TRUE.toString());
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_H2_FILE_PATH, "./build/jacg_h2db_preflight_not_exist");
        // 环境库使用独立 Tomcat（假阴性组合）
        configureWrapper.setOtherConfigList(OtherConfigFileUseListEnum.OCFULE_COMPATIBILITY_OTHER_H2_DB_PATH, "./build/jacg_h2db_tomcat_9");

        List<CompatPreflightCheckItem> itemList = new CompatibilityPreflightChecker(javaCG2ConfigureWrapper, configureWrapper).check();
        for (CompatPreflightCheckItem item : itemList) {
            logger.info("{}", item);
        }
        Assert.assertEquals(CompatPreflightCheckItem.StatusEnum.FAIL, chooseStatus(itemList, "环境库组合（内嵌容器假阴性）"));

        deleteFileIfExists(embedJarDir + "/tomcat-embed-core-9.0.1.jar");
    }

    // input-only（无 projectId）：只检查 jar_dir 与工具能力类
    @Test
    public void $test4InputOnlySkipsProjectConfig() throws IOException {
        File jarDir = Files.createTempDirectory("preflight-input-only").toFile();
        File dummyJar = new File(jarDir, "dummy.jar");
        Assert.assertTrue(dummyJar.createNewFile() || dummyJar.isFile());
        try {
            JavaCG2ConfigureWrapper javaCG2ConfigureWrapper = new JavaCG2ConfigureWrapper();
            javaCG2ConfigureWrapper.setOtherConfigList(JavaCG2OtherConfigFileUseListEnum.OCFULE_JAR_DIR,
                    jarDir.getAbsolutePath());

            ConfigureWrapper configureWrapper = new ConfigureWrapper();
            configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_USE_H2, Boolean.TRUE.toString());
            configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_H2_FILE_PATH,
                    "./build/preflight_input_only_should_be_skipped");

            List<CompatPreflightCheckItem> itemList = new CompatibilityPreflightChecker(
                    javaCG2ConfigureWrapper, configureWrapper, true, false).check();
            for (CompatPreflightCheckItem item : itemList) {
                logger.info("{}", item);
            }
            Set<String> names = itemList.stream().map(CompatPreflightCheckItem::getItem).collect(Collectors.toSet());
            Assert.assertEquals(2, itemList.size());
            Assert.assertTrue(names.contains("jar_dir 路径与 jar 计数"));
            Assert.assertTrue(names.contains("工具能力类探测"));
            Assert.assertFalse(names.contains("主库 H2 文件锁"));
            Assert.assertFalse(names.contains("环境库可达性"));
            Assert.assertTrue(CompatibilityPreflightChecker.isAllPass(itemList));
        } finally {
            dummyJar.delete();
            jarDir.delete();
        }
    }

    // 外部预检：同 JVM 持有 H2 锁降为 WARN（真实检查默认仍为 FAIL）
    @Test
    public void $test5SameJvmLockAsWarn() throws IOException {
        File jarDir = Files.createTempDirectory("preflight-same-jvm-lock").toFile();
        File dummyJar = new File(jarDir, "dummy.jar");
        Assert.assertTrue(dummyJar.createNewFile() || dummyJar.isFile());

        JavaCG2ConfigureWrapper javaCG2ConfigureWrapper = new JavaCG2ConfigureWrapper();
        javaCG2ConfigureWrapper.setOtherConfigList(JavaCG2OtherConfigFileUseListEnum.OCFULE_JAR_DIR,
                jarDir.getAbsolutePath());

        ConfigureWrapper configureWrapper = new ConfigureWrapper();
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_USE_H2, Boolean.TRUE.toString());
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_H2_FILE_PATH, "./build/preflight_locked");

        Assert.assertTrue(new File(LOCKED_DB_FILE_PATH).createNewFile() || new File(LOCKED_DB_FILE_PATH).isFile());
        try (FileChannel fileChannel = FileChannel.open(new File(LOCKED_DB_FILE_PATH).toPath(), StandardOpenOption.WRITE);
             FileLock ignored = fileChannel.tryLock()) {
            Assert.assertNotNull(ignored);

            List<CompatPreflightCheckItem> itemList = new CompatibilityPreflightChecker(
                    javaCG2ConfigureWrapper, configureWrapper, true, true, true).check();
            for (CompatPreflightCheckItem item : itemList) {
                logger.info("{}", item);
            }
            Assert.assertEquals(CompatPreflightCheckItem.StatusEnum.WARN, chooseStatus(itemList, "主库 H2 文件锁"));
        } finally {
            dummyJar.delete();
            jarDir.delete();
            deleteFileIfExists(LOCKED_DB_FILE_PATH);
        }
    }

    private CompatPreflightCheckItem.StatusEnum chooseStatus(List<CompatPreflightCheckItem> itemList, String itemName) {
        for (CompatPreflightCheckItem item : itemList) {
            if (item.getItem().equals(itemName)) {
                return item.getStatus();
            }
        }
        Assert.fail("未找到体检项 " + itemName);
        return null;
    }

    private void deleteFileIfExists(String filePath) {
        File file = new File(filePath);
        if (file.exists() && !file.delete()) {
            logger.warn("删除文件失败 {}", file.getAbsolutePath());
        }
    }
}
