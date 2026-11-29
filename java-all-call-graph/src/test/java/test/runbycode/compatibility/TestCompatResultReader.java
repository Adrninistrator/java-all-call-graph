package test.runbycode.compatibility;

import com.adrninistrator.jacg.compatibility.CompatibilityPriorityEnum;
import com.adrninistrator.jacg.compatibility.result.CompatResultReader;
import com.adrninistrator.jacg.compatibility.result.CompatResultRecord;
import com.adrninistrator.jacg.compatibility.runner.RunnerJarCompatibilityCheckFast;
import com.adrninistrator.jacg.writer.WriterSupportHeader;
import org.junit.Assert;
import org.junit.Test;
import org.junit.runner.RunWith;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import test.runbycode.junit.JUnit4ClassRunnerSortMethod;

import java.io.File;
import java.util.List;

/**
 * 兼容性检查结果文件读取器（CompatResultReader）的测试
 * 通过 WriterSupportHeader 生成真实格式的结果文件（与检查流程同一写出组件），再验证解析与过滤
 *
 * @author adrninistrator
 * @date 2026/8/16
 */
@RunWith(JUnit4ClassRunnerSortMethod.class)
public class TestCompatResultReader {

    private static final Logger logger = LoggerFactory.getLogger(TestCompatResultReader.class);

    private static final String RESULT_FILE_PATH = "./build/compat_result_reader_test.md";

    // 通过 WriterSupportHeader 生成结果文件（与检查流程同一写出组件，保证格式一致）
    @Test
    public void $test0GenResultFile() throws Exception {
        deleteFileIfExists(RESULT_FILE_PATH);
        try (WriterSupportHeader writer = new WriterSupportHeader(RESULT_FILE_PATH, RunnerJarCompatibilityCheckFast.FILE_HEADER)) {
            // 记录1：P0，链非空，引用方即项目类
            writer.writeDataInLine("com.example.service.OrderService", "", "com/example/service/OrderService.class",
                    "/repo/app.jar", "/", "javax.annotation.PostConstruct",
                    "com.example.Main>com.example.service.OrderService>javax.annotation.PostConstruct", "P0");
            // 记录2：P2B，链穿两个库
            writer.writeDataInLine("com.example.lib.CacheClient", "ConditionalOnClass(com.example.lib.RedisClient)", "com/example/lib/CacheClient.class",
                    "/repo/lib/cache-1.0.jar", "/", "cn.example.apm.Tracing",
                    "com.example.Main>com.example.config.CacheConfig>com.example.lib.CacheClient>cn.example.apm.Tracing", "P2B");
            // 记录3：P1，同缺失类不同引用方
            writer.writeDataInLine("com.example.service.UserService", "", "com/example/service/UserService.class",
                    "/repo/app.jar", "/", "javax.annotation.PostConstruct",
                    "com.example.Main>com.example.service.UserService>javax.annotation.PostConstruct", "P1");
            // 记录4：P3，链空
            writer.writeDataInLine("org.eclipse.jetty.server.Server", "", "org/eclipse/jetty/server/Server.class",
                    "/repo/lib/spring.jar", "/", "org.eclipse.jetty.websocket.WebSocket", "", "P3");
        }
        Assert.assertTrue(new File(RESULT_FILE_PATH).isFile());
    }

    // 验证解析与过滤
    @Test
    public void $test1ParseAndQuery() {
        CompatResultReader reader = new CompatResultReader(RESULT_FILE_PATH);

        // 全部记录
        List<CompatResultRecord> allRecords = reader.getAllRecords();
        Assert.assertEquals(4, allRecords.size());

        // 字段内容抽查（记录1）
        CompatResultRecord record1 = allRecords.get(0);
        Assert.assertEquals("com.example.service.OrderService", record1.getErClassName());
        Assert.assertEquals("javax.annotation.PostConstruct", record1.getEeClassName());
        Assert.assertEquals("P0", record1.getPriority());
        Assert.assertEquals("/repo/app.jar", record1.getErJarFullPath());

        // 按类名查询（引用方与被引用方均命中）
        Assert.assertEquals(2, reader.queryByClassName("javax.annotation.PostConstruct").size());
        Assert.assertEquals(1, reader.queryByClassName("com.example.lib.CacheClient").size());
        Assert.assertTrue(reader.queryByClassName("com.notexist.Clazz").isEmpty());

        // 按链经过类查询：中间节点/顶层项目类/缺失类
        Assert.assertEquals(1, reader.queryChainsThroughClass("com.example.config.CacheConfig").size());
        Assert.assertEquals(3, reader.queryChainsThroughClass("com.example.Main").size());
        Assert.assertEquals(2, reader.queryChainsThroughClass("javax.annotation.PostConstruct").size());
        Assert.assertTrue(reader.queryChainsThroughClass("com.notexist.Clazz").isEmpty());

        // 按优先级查询
        Assert.assertEquals(1, reader.queryByPriority(CompatibilityPriorityEnum.P0).size());
        Assert.assertEquals(1, reader.queryByPriority(CompatibilityPriorityEnum.P2B).size());
        Assert.assertEquals(1, reader.queryByPriority(CompatibilityPriorityEnum.P3).size());
        Assert.assertTrue(reader.queryByPriority(CompatibilityPriorityEnum.P2).isEmpty());

        // 按缺失类根包过滤
        Assert.assertEquals(2, reader.queryByEePackagePrefix("javax.annotation.").size());
        Assert.assertEquals(1, reader.queryByEePackagePrefix("org.eclipse.jetty.").size());

        // 静态 parse 与边界：不存在的文件、空文件、仅表头文件
        Assert.assertTrue(CompatResultReader.parse("./build/not_exist_file.md").isEmpty());
    }

    // 验证空文件与仅表头文件
    @Test
    public void $test2EmptyAndHeaderOnly() throws Exception {
        String emptyFilePath = "./build/compat_result_reader_empty.md";
        String headerOnlyFilePath = "./build/compat_result_reader_header_only.md";
        deleteFileIfExists(emptyFilePath);
        deleteFileIfExists(headerOnlyFilePath);

        Assert.assertTrue(new File(emptyFilePath).createNewFile());
        Assert.assertTrue(CompatResultReader.parse(emptyFilePath).isEmpty());

        try (WriterSupportHeader writer = new WriterSupportHeader(headerOnlyFilePath, RunnerJarCompatibilityCheckFast.FILE_HEADER)) {
            // 不写数据，仅表头
            writer.writeLine(RunnerJarCompatibilityCheckFast.FILE_HEADER);
        }
        Assert.assertTrue(CompatResultReader.parse(headerOnlyFilePath).isEmpty());
    }

    private void deleteFileIfExists(String filePath) {
        File file = new File(filePath);
        if (file.exists() && !file.delete()) {
            logger.warn("删除文件失败 {}", file.getAbsolutePath());
        }
    }
}
