package test.runbycodemain.db;

import com.adrninistrator.jacg.common.JACGConstants;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.conf.enums.ConfigDbKeyEnum;
import com.adrninistrator.jacg.conf.enums.ConfigKeyEnum;
import com.adrninistrator.jacg.dto.writedb.WriteDbResult;
import com.adrninistrator.jacg.runner.RunnerWriteDb;
import com.adrninistrator.javacg2.common.JavaCG2Constants;
import com.adrninistrator.javacg2.conf.JavaCG2ConfigureWrapper;
import com.adrninistrator.javacg2.conf.enums.JavaCG2ConfigKeyEnum;
import com.adrninistrator.javacg2.conf.enums.JavaCG2OtherConfigFileUseListEnum;
import com.adrninistrator.javacg2.dto.counter.JavaCG2Counter;
import org.junit.Assert;
import org.junit.Test;
import org.junit.runner.RunWith;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import test.annotation.JACGExample;
import test.runbycode.config.TestConfigGenerator;
import test.runbycode.junit.JUnit4ClassRunnerSortMethod;

import java.io.File;
import java.sql.Connection;
import java.sql.DriverManager;
import java.sql.PreparedStatement;
import java.sql.ResultSet;
import java.sql.SQLException;
import java.sql.Statement;
import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * 分析 gradlew gen_run_jar 命令生成的结果（jar_output_dir 目录），以其中生成的 jar 作为解析输入，
 * 分别写入 H2 与 MySQL 数据库，通过 RunnerWriteDb 返回的 WriteDbResult 获取并比较不同步骤执行耗时（写入速度）
 *
 * <p>注意：本测试不通过 JACGTestUtil.useLocalConfig 使用本地配置参数，
 * 需要显式控制每次执行使用的数据库（H2/MySQL），避免被本地配置覆盖
 *
 * @author adrninistrator
 * @date 2026/8/9
 */
@RunWith(JUnit4ClassRunnerSortMethod.class)
@JACGExample(title = "分析gen_run_jar生成结果，比较MySQL与H2写入与查询速度",
        desc = {"需要先执行 gradlew gen_run_jar 生成 jar_output_dir 目录（包含 jar/run_jacg.jar 与 lib/依赖jar）",
                "需要本机可访问 MySQL：jdbc:mysql://127.0.0.1:3307/testdb（用户名 test 密码 123456）",
                "将 gen_run_jar 生成的 jar 解析后分别写入 H2 与 MySQL，比较各步骤执行耗时（写入速度）",
                "基于写入的相同数据，使用 jacg 真实的查询模式比较 MySQL 与 H2 的查询性能"})
public class TestWriteDbSpeedCompareMySQLAndH2 {

    private static final Logger logger = LoggerFactory.getLogger(TestWriteDbSpeedCompareMySQLAndH2.class);

    // gen_run_jar 命令生成的目录及产物
    private static final String JAR_OUTPUT_DIR = "jar_output_dir";
    private static final String RUN_JAR_DIR = JAR_OUTPUT_DIR + "/jar";
    private static final String RUN_JAR_FILE_PATH = RUN_JAR_DIR + "/run_jacg.jar";
    private static final String LIB_DIR = JAR_OUTPUT_DIR + "/lib";

    /*
        是否连 lib 目录中的依赖jar一起解析
        false: 只解析 jar/run_jacg.jar（约1.3MB），解析阶段耗时短，写入数据量足够用于比较写入速度
        true:  连 lib/（数十MB依赖jar）一起解析，数据量更大更接近生产规模，但解析阶段耗时很长（可能需几十分钟），适合专门做基准测试时开启
     */
    private static final boolean PARSE_LIB_DIR = false;

    // 比较写入速度使用的H2数据库文件路径（每次执行前删除，从空库开始写入）
    private static final String H2_DB_FILE_PATH = "./build/jacg_h2db_speed_compare";

    // 本机 MySQL 配置（与 TestUseMySQL 使用的配置一致）
    private static final String MYSQL_DB_URL =
            "jdbc:mysql://127.0.0.1:3307/testdb?useUnicode=true&characterEncoding=UTF-8&serverTimezone=Asia/Shanghai&rewriteBatchedStatements=true";
    private static final String MYSQL_DB_USERNAME = "test";
    private static final String MYSQL_DB_PASSWORD = "123456";

    // H2 数据库JDBC URL（与 DbOperator 初始化 H2 数据源使用的参数一致，仅将 INIT 改为直接设置 schema）
    private static final String H2_JDBC_URL = JACGConstants.H2_PROTOCOL + H2_DB_FILE_PATH +
            ";MODE=MySQL;DATABASE_TO_LOWER=TRUE;CASE_INSENSITIVE_IDENTIFIERS=TRUE;INIT=SET SCHEMA jacg";

    // 方法调用关系表名（带 app.name 后缀）
    private static final String TABLE_METHOD_CALL = JACGConstants.TABLE_PREFIX + "method_call_" + TestConfigGenerator.RUN_BY_CODE_APP_NAME;

    // 查询性能对比时，每种查询的采样参数数量上限
    private static final int QUERY_SAMPLE_MAX_NUM = 100;

    // 查询性能对比时，每种查询计时重复执行的轮数
    private static final int QUERY_RUN_TIMES = 3;

    // 需要解析的jar文件或目录列表，在 $test0AnalyzeGenRunJarResult 中生成
    private static final List<String> jarPathList = new ArrayList<>();

    // H2 与 MySQL 写库的结果信息（包含不同步骤执行耗时）
    private static WriteDbResult h2WriteDbResult;
    private static WriteDbResult mySqlWriteDbResult;

    // 分析 gradlew gen_run_jar 命令生成的结果
    @Test
    public void $test0AnalyzeGenRunJarResult() {
        File jarOutputDir = new File(JAR_OUTPUT_DIR);
        Assert.assertTrue("gen_run_jar 生成的目录不存在，需要先执行命令: gradlew gen_run_jar ，目录: " + jarOutputDir.getAbsolutePath(),
                jarOutputDir.isDirectory());

        // 检查生成的可执行jar
        File runJarFile = new File(RUN_JAR_FILE_PATH);
        Assert.assertTrue("gen_run_jar 生成的jar不存在，需要先执行命令: gradlew gen_run_jar ，文件: " + runJarFile.getAbsolutePath(),
                runJarFile.isFile());
        Assert.assertTrue("gen_run_jar 生成的jar内容为空，文件: " + RUN_JAR_FILE_PATH, runJarFile.length() > 0L);
        logger.info("gen_run_jar 生成的jar: {} ，大小: {} 字节", runJarFile.getAbsolutePath(), runJarFile.length());

        // 检查生成的依赖jar目录
        File libDir = new File(LIB_DIR);
        Assert.assertTrue("gen_run_jar 生成的lib目录不存在，需要先执行命令: gradlew gen_run_jar ，目录: " + libDir.getAbsolutePath(),
                libDir.isDirectory());
        File[] libJarFiles = libDir.listFiles((dir, name) -> name.endsWith(".jar"));
        Assert.assertNotNull("gen_run_jar 生成的lib目录读取失败，目录: " + LIB_DIR, libJarFiles);
        Assert.assertTrue("gen_run_jar 生成的lib目录中没有jar文件，目录: " + LIB_DIR, libJarFiles.length > 0);
        long libTotalSize = 0L;
        for (File libJarFile : libJarFiles) {
            libTotalSize += libJarFile.length();
        }
        logger.info("gen_run_jar 生成的lib目录: {} ，jar数量: {} ，总大小: {} 字节", libDir.getAbsolutePath(), libJarFiles.length, libTotalSize);

        // 后续测试解析 gen_run_jar 生成的可执行jar（及依赖jar，由 PARSE_LIB_DIR 控制）
        jarPathList.add(RUN_JAR_DIR);
        if (PARSE_LIB_DIR) {
            jarPathList.add(LIB_DIR);
        }
        logger.info("后续测试需要解析的jar文件或目录: {}", jarPathList);
    }

    // 将 gen_run_jar 生成的jar解析结果写入 H2 数据库
    @Test
    public void $test1WriteDb2H2() {
        Assert.assertFalse("需要先执行 $test0AnalyzeGenRunJarResult", jarPathList.isEmpty());
        // 删除旧的H2数据库文件，保证从空库开始写入
        deleteH2DbFiles();

        RunnerWriteDb runnerWriteDb = new RunnerWriteDb(genJavaCG2ConfigureWrapper(), genConfigureWrapper4H2());
        Assert.assertTrue(runnerWriteDb.run());
        h2WriteDbResult = runnerWriteDb.getWriteDbResult();
        Assert.assertNotNull(h2WriteDbResult);
        logger.info("H2 写数据库完毕，耗时拆分：\n{}", h2WriteDbResult.genStepSpendText());
    }

    // 将 gen_run_jar 生成的jar解析结果写入 MySQL 数据库
    @Test
    public void $test2WriteDb2MySQL() {
        Assert.assertFalse("需要先执行 $test0AnalyzeGenRunJarResult", jarPathList.isEmpty());

        RunnerWriteDb runnerWriteDb = new RunnerWriteDb(genJavaCG2ConfigureWrapper(), genConfigureWrapper4MySQL());
        Assert.assertTrue(runnerWriteDb.run());
        mySqlWriteDbResult = runnerWriteDb.getWriteDbResult();
        Assert.assertNotNull(mySqlWriteDbResult);
        logger.info("MySQL 写数据库完毕，耗时拆分：\n{}", mySqlWriteDbResult.genStepSpendText());
    }

    // 比较 MySQL 与 H2 的写入速度（各步骤执行耗时）
    @Test
    public void $test3CompareWriteSpeed() {
        Assert.assertNotNull("需要先执行 $test1WriteDb2H2", h2WriteDbResult);
        Assert.assertNotNull("需要先执行 $test2WriteDb2MySQL", mySqlWriteDbResult);

        // 校验两种数据库写入的记录总数一致，确保比较的是相同数据量
        long h2RowNum = getTotalWriteDbNum(h2WriteDbResult);
        long mySqlRowNum = getTotalWriteDbNum(mySqlWriteDbResult);
        Assert.assertTrue("写入记录总数应大于0，H2: " + h2RowNum, h2RowNum > 0L);
        Assert.assertEquals("H2与MySQL写入的记录总数应一致，否则不能比较写入速度", h2RowNum, mySqlRowNum);

        // 按步骤名汇总耗时并对比（保持步骤出现顺序）
        Map<String, Long> h2StepSpendMap = h2WriteDbResult.getStepSpendMap();
        Map<String, Long> mySqlStepSpendMap = mySqlWriteDbResult.getStepSpendMap();
        Set<String> stepNameSet = new LinkedHashSet<>(h2StepSpendMap.keySet());
        stepNameSet.addAll(mySqlStepSpendMap.keySet());

        StringBuilder stringBuilder = new StringBuilder();
        stringBuilder.append("MySQL 与 H2 写数据库各步骤耗时对比（毫秒），写入记录总数: ").append(h2RowNum).append(JavaCG2Constants.NEW_LINE);
        stringBuilder.append("步骤名\tH2\tMySQL");
        for (String stepName : stepNameSet) {
            stringBuilder.append(JavaCG2Constants.NEW_LINE).append(stepName)
                    .append("\t").append(h2StepSpendMap.getOrDefault(stepName, -1L))
                    .append("\t").append(mySqlStepSpendMap.getOrDefault(stepName, -1L));
        }
        stringBuilder.append(JavaCG2Constants.NEW_LINE);
        stringBuilder.append("解析阶段耗时\t").append(h2WriteDbResult.getParseSpendMillis())
                .append("\t").append(mySqlWriteDbResult.getParseSpendMillis()).append(JavaCG2Constants.NEW_LINE);
        stringBuilder.append("写库阶段耗时\t").append(h2WriteDbResult.getWriteDbSpendMillis())
                .append("\t").append(mySqlWriteDbResult.getWriteDbSpendMillis()).append(JavaCG2Constants.NEW_LINE);
        stringBuilder.append("总耗时\t").append(h2WriteDbResult.getTotalSpendMillis())
                .append("\t").append(mySqlWriteDbResult.getTotalSpendMillis());
        logger.info("{}", stringBuilder);

        Assert.assertTrue("H2写库阶段耗时应大于0", h2WriteDbResult.getWriteDbSpendMillis() > 0L);
        Assert.assertTrue("MySQL写库阶段耗时应大于0", mySqlWriteDbResult.getWriteDbSpendMillis() > 0L);

        // 写库阶段耗时倍数关系，仅打印不断言（哪种数据库更快与环境相关）
        if (mySqlWriteDbResult.getWriteDbSpendMillis() >= h2WriteDbResult.getWriteDbSpendMillis()) {
            logger.info("写库阶段耗时 MySQL 为 H2 的 {} 倍",
                    String.format("%.2f", (double) mySqlWriteDbResult.getWriteDbSpendMillis() / h2WriteDbResult.getWriteDbSpendMillis()));
        } else {
            logger.info("写库阶段耗时 H2 为 MySQL 的 {} 倍",
                    String.format("%.2f", (double) h2WriteDbResult.getWriteDbSpendMillis() / mySqlWriteDbResult.getWriteDbSpendMillis()));
        }
    }

    // 比较 MySQL 与 H2 的查询性能（基于 $test1/$test2 写入的相同数据，使用 jacg 真实的查询模式）
    @Test
    public void $test4CompareQuerySpeed() throws Exception {
        Assert.assertNotNull("需要先执行 $test1WriteDb2H2", h2WriteDbResult);
        Assert.assertNotNull("需要先执行 $test2WriteDb2MySQL", mySqlWriteDbResult);

        try (Connection h2Conn = DriverManager.getConnection(H2_JDBC_URL, "", "");
             Connection mySqlConn = DriverManager.getConnection(MYSQL_DB_URL, MYSQL_DB_USERNAME, MYSQL_DB_PASSWORD)) {
            doCompareQuerySpeed(h2Conn, mySqlConn);
        }
    }

    // 执行查询性能对比
    private void doCompareQuerySpeed(Connection h2Conn, Connection mySqlConn) throws SQLException {
        // 从H2采样查询参数（两库写入的记录一致，同一套采样参数对两边均有效）
        List<Object[]> callIdParams = sampleParams(h2Conn,
                "select call_id from " + TABLE_METHOD_CALL + " where call_id % 997 = 0", 1);
        Assert.assertFalse("方法调用关系表无数据，无法比较查询性能 " + TABLE_METHOD_CALL, callIdParams.isEmpty());
        List<Object[]> callerHashParams = sampleParams(h2Conn,
                "select distinct caller_method_hash from " + TABLE_METHOD_CALL + " where call_id % 1499 = 0", 1);
        List<Object[]> calleeHashParams = sampleParams(h2Conn,
                "select distinct callee_method_hash from " + TABLE_METHOD_CALL + " where call_id % 1499 = 0", 1);
        List<Object[]> callerCalleeParams = sampleParams(h2Conn,
                "select caller_method_hash, callee_simple_class_name, callee_method_name from " + TABLE_METHOD_CALL + " where call_id % 1499 = 0", 3);

        // 根据采样的类名生成LIKE前缀参数（唯一类名可能为简单类名，取前2个字符作为前缀）
        String likeParam = ((String) callerCalleeParams.get(0)[1]).substring(0, 2) + "%";

        /*
            查询用例，参考 jacg 生成调用链时使用的查询（MethodCallHandler 等）：
            主键点查、按调用方/被调用方方法hash索引查询、组合条件查询、LIKE前缀统计、全表count
         */
        List<QueryCase> queryCaseList = new ArrayList<>();
        queryCaseList.add(new QueryCase("主键点查",
                "select * from " + TABLE_METHOD_CALL + " where call_id = ?", callIdParams));
        queryCaseList.add(new QueryCase("按调用方方法hash查询（生成向下调用链）",
                "select * from " + TABLE_METHOD_CALL + " where caller_method_hash = ?", callerHashParams));
        queryCaseList.add(new QueryCase("按被调用方方法hash查询（生成向上调用链）",
                "select * from " + TABLE_METHOD_CALL + " where callee_method_hash = ?", calleeHashParams));
        queryCaseList.add(new QueryCase("调用方hash+被调用方类名+方法名组合查询",
                "select * from " + TABLE_METHOD_CALL + " where caller_method_hash = ? and callee_simple_class_name = ? and callee_method_name = ?",
                callerCalleeParams));
        queryCaseList.add(new QueryCase("调用方类名前缀LIKE统计",
                "select count(*) from " + TABLE_METHOD_CALL + " where caller_simple_class_name like ?",
                Collections.singletonList(new Object[]{likeParam})));
        queryCaseList.add(new QueryCase("全表count统计",
                "select count(*) from " + TABLE_METHOD_CALL, Collections.singletonList(new Object[0])));

        StringBuilder stringBuilder = new StringBuilder();
        stringBuilder.append("MySQL 与 H2 查询性能对比（数据库表 ").append(TABLE_METHOD_CALL)
                .append("，每种查询执行 ").append(QUERY_RUN_TIMES).append(" 轮）:").append(JavaCG2Constants.NEW_LINE);
        stringBuilder.append("查询类型\t采样参数数\tH2总耗时(毫秒)\tMySQL总耗时(毫秒)\tH2平均(毫秒)\tMySQL平均(毫秒)\t查询返回行数");
        for (QueryCase queryCase : queryCaseList) {
            QueryRunResult h2Result = runQueryCase(h2Conn, queryCase);
            QueryRunResult mySqlResult = runQueryCase(mySqlConn, queryCase);
            // 两库数据一致，同一查询返回的行数应相同
            Assert.assertEquals("H2与MySQL同一查询返回的行数应一致: " + queryCase.name, h2Result.rowNum, mySqlResult.rowNum);
            long queryTimes = (long) queryCase.paramsList.size() * QUERY_RUN_TIMES;
            stringBuilder.append(JavaCG2Constants.NEW_LINE).append(queryCase.name)
                    .append("\t").append(queryCase.paramsList.size())
                    .append("\t").append(h2Result.spendMillis)
                    .append("\t").append(mySqlResult.spendMillis)
                    .append("\t").append(String.format("%.3f", (double) h2Result.spendMillis / queryTimes))
                    .append("\t").append(String.format("%.3f", (double) mySqlResult.spendMillis / queryTimes))
                    .append("\t").append(h2Result.rowNum / QUERY_RUN_TIMES);
        }
        logger.info("{}", stringBuilder);
    }

    // 采样查询参数，从指定数据库查询并限制数量
    private List<Object[]> sampleParams(Connection conn, String sql, int columnNum) throws SQLException {
        List<Object[]> paramsList = new ArrayList<>();
        try (Statement statement = conn.createStatement();
             ResultSet rs = statement.executeQuery(sql)) {
            while (rs.next() && paramsList.size() < QUERY_SAMPLE_MAX_NUM) {
                Object[] params = new Object[columnNum];
                for (int i = 0; i < columnNum; i++) {
                    params[i] = rs.getObject(i + 1);
                }
                paramsList.add(params);
            }
        }
        return paramsList;
    }

    // 执行一个查询用例（先预热一轮，再计时执行 QUERY_RUN_TIMES 轮），返回总耗时与总行数
    private QueryRunResult runQueryCase(Connection conn, QueryCase queryCase) throws SQLException {
        // 预热一轮，排除首次加载/编译执行计划的影响
        executeQueryCase(conn, queryCase);
        long totalRowNum = 0L;
        long startTime = System.currentTimeMillis();
        for (int i = 0; i < QUERY_RUN_TIMES; i++) {
            totalRowNum += executeQueryCase(conn, queryCase);
        }
        return new QueryRunResult(System.currentTimeMillis() - startTime, totalRowNum);
    }

    // 执行一个查询用例的全部采样参数，返回查询结果的总行数
    private long executeQueryCase(Connection conn, QueryCase queryCase) throws SQLException {
        long rowNum = 0L;
        try (PreparedStatement ps = conn.prepareStatement(queryCase.sql)) {
            for (Object[] params : queryCase.paramsList) {
                for (int i = 0; i < params.length; i++) {
                    ps.setObject(i + 1, params[i]);
                }
                try (ResultSet rs = ps.executeQuery()) {
                    while (rs.next()) {
                        rowNum++;
                    }
                }
            }
        }
        return rowNum;
    }

    // 查询用例
    private static class QueryCase {
        private final String name;
        private final String sql;
        private final List<Object[]> paramsList;

        private QueryCase(String name, String sql, List<Object[]> paramsList) {
            this.name = name;
            this.sql = sql;
            this.paramsList = paramsList;
        }
    }

    // 查询用例执行结果
    private static class QueryRunResult {
        private final long spendMillis;
        private final long rowNum;

        private QueryRunResult(long spendMillis, long rowNum) {
            this.spendMillis = spendMillis;
            this.rowNum = rowNum;
        }
    }

    // 生成 java-callgraph2 使用的配置参数包装类（与 TestConfigGenerator.genJavaCG2ConfigureWrapper 的主要配置一致，解析 gen_run_jar 生成的jar）
    private JavaCG2ConfigureWrapper genJavaCG2ConfigureWrapper() {
        JavaCG2ConfigureWrapper javaCG2ConfigureWrapper = new JavaCG2ConfigureWrapper();
        javaCG2ConfigureWrapper.setMainConfig(JavaCG2ConfigKeyEnum.CKE_PARSE_METHOD_CALL_TYPE_VALUE, Boolean.TRUE.toString());
        javaCG2ConfigureWrapper.setMainConfig(JavaCG2ConfigKeyEnum.CKE_FIRST_PARSE_INIT_METHOD_TYPE, Boolean.TRUE.toString());
        javaCG2ConfigureWrapper.setMainConfig(JavaCG2ConfigKeyEnum.CKE_LOG_METHOD_SPEND_TIME, Boolean.TRUE.toString());
        javaCG2ConfigureWrapper.setMainConfig(JavaCG2ConfigKeyEnum.CKE_CONTINUE_WHEN_ERROR, Boolean.FALSE.toString());
        javaCG2ConfigureWrapper.setMainConfig(JavaCG2ConfigKeyEnum.CKE_OUTPUT_FILE_EXT, JavaCG2Constants.EXT_MD);
        javaCG2ConfigureWrapper.setMainConfig(JavaCG2ConfigKeyEnum.CKE_ANALYSE_FIELD_RELATIONSHIP, Boolean.TRUE.toString());
        javaCG2ConfigureWrapper.setOtherConfigList(JavaCG2OtherConfigFileUseListEnum.OCFULE_JAR_DIR,
                jarPathList.toArray(new String[0]));
        return javaCG2ConfigureWrapper;
    }

    // 生成基本的配置参数包装类
    private ConfigureWrapper genBaseConfigureWrapper() {
        ConfigureWrapper configureWrapper = new ConfigureWrapper();
        // 设置基本的配置参数（app.name、线程数、批量写入大小等）
        TestConfigGenerator.setBaseConfig(configureWrapper);
        // 写数据库表之前执行 DROP 操作，保证重复执行时从空表开始写入
        configureWrapper.setMainConfig(ConfigKeyEnum.CKE_DROP_OR_TRUNCATE_TABLE, Boolean.TRUE.toString());
        return configureWrapper;
    }

    // 生成使用 H2 数据库的配置参数包装类
    private ConfigureWrapper genConfigureWrapper4H2() {
        ConfigureWrapper configureWrapper = genBaseConfigureWrapper();
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_USE_H2, Boolean.TRUE.toString());
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_H2_FILE_PATH, H2_DB_FILE_PATH);
        return configureWrapper;
    }

    // 生成使用 MySQL 数据库的配置参数包装类
    private ConfigureWrapper genConfigureWrapper4MySQL() {
        ConfigureWrapper configureWrapper = genBaseConfigureWrapper();
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_USE_H2, Boolean.FALSE.toString());
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_DRIVER_NAME, com.mysql.cj.jdbc.Driver.class.getName());
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_URL, MYSQL_DB_URL);
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_USERNAME, MYSQL_DB_USERNAME);
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_PASSWORD, MYSQL_DB_PASSWORD);
        return configureWrapper;
    }

    // 删除旧的H2数据库文件
    private void deleteH2DbFiles() {
        deleteFileIfExists(H2_DB_FILE_PATH + JACGConstants.H2_FILE_EXT);
        deleteFileIfExists(H2_DB_FILE_PATH + ".trace.db");
    }

    private void deleteFileIfExists(String filePath) {
        File file = new File(filePath);
        if (file.exists() && !file.delete()) {
            logger.warn("删除文件失败 {}", file.getAbsolutePath());
        }
    }

    // 获取写入数据库的记录总数
    private long getTotalWriteDbNum(WriteDbResult writeDbResult) {
        long totalNum = 0L;
        for (Map.Entry<String, JavaCG2Counter> entry : writeDbResult.getWriteDbNumMap().entrySet()) {
            totalNum += entry.getValue().getCount();
        }
        return totalNum;
    }
}
