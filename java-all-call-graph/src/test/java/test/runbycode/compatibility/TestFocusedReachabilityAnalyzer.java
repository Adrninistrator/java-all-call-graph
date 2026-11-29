package test.runbycode.compatibility;

import com.adrninistrator.jacg.compatibility.FrameworkEntryAnnotationEnum;
import com.adrninistrator.jacg.compatibility.handler.CompatibilityEvidenceHandler;
import com.adrninistrator.jacg.compatibility.handler.FocusedReachabilityAnalyzer;
import com.adrninistrator.jacg.compatibility.result.CompatResultRecord;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.conf.enums.ConfigDbKeyEnum;
import com.adrninistrator.jacg.dboper.DbInitializer;
import com.adrninistrator.jacg.dboper.DbOperWrapper;
import com.adrninistrator.jacg.dto.compatibility.ReachabilityVerdict;
import com.adrninistrator.jacg.dto.compatibility.UsagePointReachability;
import com.adrninistrator.jacg.runner.RunnerWriteDb;
import com.adrninistrator.javacg2.conf.JavaCG2ConfigureWrapper;
import com.adrninistrator.javacg2.conf.enums.JavaCG2ConfigKeyEnum;
import com.adrninistrator.javacg2.conf.enums.JavaCG2OtherConfigFileUseListEnum;
import com.adrninistrator.javacg2.util.JavaCG2Util;
import org.apache.commons.lang3.StringUtils;
import org.junit.Assert;
import org.junit.Test;
import org.junit.runner.RunWith;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import test.runbycode.junit.JUnit4ClassRunnerSortMethod;

import java.io.File;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

/**
 * focused可达性判定器（FocusedReachabilityAnalyzer，12 文^ §4 功能a）的测试
 *
 * 流程：写focused方法级小库（run_jacg.jar=应用jar + spring-context/commons-codec=lib jar）→
 *      动态发现真实调用边构造"缺失类"记录 → 执行判定并校验四类结论
 *
 * 小库中的jar归属约定：run_jacg.jar（jar_output_dir/jar，不含/lib/）= 应用jar；lib/ 下 = lib jar
 *
 * @author adrninistrator
 * @date 2026/9/14
 */
@RunWith(JUnit4ClassRunnerSortMethod.class)
public class TestFocusedReachabilityAnalyzer {

    private static final Logger logger = LoggerFactory.getLogger(TestFocusedReachabilityAnalyzer.class);

    private static final String RUN_JAR = "jar_output_dir/jar/run_jacg.jar";
    private static final String SPRING_CONTEXT_JAR = "jar_output_dir/lib/spring-context-5.3.39.jar";
    private static final String COMMONS_CODEC_JAR = "jar_output_dir/lib/commons-codec-1.17.1.jar";

    // focused小库（方法级完整解析）
    private static final String FOCUSED_DB_FILE_PATH = "./build/jacg_h2db_reach_test";

    // 判定深度上限
    private static final int MAX_DEPTH = 20;

    // $test0WriteFocusedDb 生成的focused小库的只读DbOperWrapper（后续测试共用）
    private static DbOperWrapper focusedDbOperWrapper;

    // 入口注解枚举的全项验证（纯内存）
    @Test
    public void $test0FrameworkEntryAnnotationEnum() {
        // 全部枚举项可命中
        for (FrameworkEntryAnnotationEnum annotationEnum : FrameworkEntryAnnotationEnum.values()) {
            Assert.assertTrue(FrameworkEntryAnnotationEnum.match(annotationEnum.getAnnotationName()));
        }
        // 非命中：null/空/未收录的注解
        Assert.assertFalse(FrameworkEntryAnnotationEnum.match(null));
        Assert.assertFalse(FrameworkEntryAnnotationEnum.match(""));
        Assert.assertFalse(FrameworkEntryAnnotationEnum.match("org.springframework.stereotype.Component"));
        Assert.assertFalse(FrameworkEntryAnnotationEnum.match("java.lang.Override"));
        Assert.assertFalse(FrameworkEntryAnnotationEnum.match("javax.annotation.PostConstructXX"));
        logger.info("入口注解枚举验证通过，共 {} 项", FrameworkEntryAnnotationEnum.values().length);
    }

    // 写focused方法级小库：run_jacg.jar（应用jar）+ spring-context/commons-codec（lib jar）
    @Test
    public void $test1WriteFocusedDb() {
        Assert.assertTrue("需要先执行 gradlew gen_run_jar", new File(RUN_JAR).isFile());
        deleteFileIfExists(FOCUSED_DB_FILE_PATH + ".mv.db");
        deleteFileIfExists(FOCUSED_DB_FILE_PATH + ".trace.db");

        JavaCG2ConfigureWrapper javaCG2ConfigureWrapper = new JavaCG2ConfigureWrapper(false, null);
        javaCG2ConfigureWrapper.setOtherConfigList(JavaCG2OtherConfigFileUseListEnum.OCFULE_JAR_DIR,
                new String[]{RUN_JAR, SPRING_CONTEXT_JAR, COMMONS_CODEC_JAR});
        // 与兼容性深挖一致：关闭类型/值解析
        javaCG2ConfigureWrapper.setMainConfig(JavaCG2ConfigKeyEnum.CKE_PARSE_METHOD_CALL_TYPE_VALUE, Boolean.FALSE.toString());

        ConfigureWrapper focusedConfigureWrapper = new ConfigureWrapper(false, null);
        focusedConfigureWrapper.useEmptyAppNameH2Db();
        focusedConfigureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_H2_FILE_PATH, FOCUSED_DB_FILE_PATH);

        Assert.assertTrue(new RunnerWriteDb(javaCG2ConfigureWrapper, focusedConfigureWrapper).run());

        // 生成只读访问对象（后续测试共用）
        focusedDbOperWrapper = genReadDbOperWrapper();
        Assert.assertNotNull(focusedDbOperWrapper);
    }

    // 应用入口：run_jacg.jar（应用jar）中的方法调用 commons-codec 的类——使用点在应用jar中，深度0即判可达
    @Test
    public void $test2AppEntry() {
        checkFocusedDbReady();

        // 动态发现：JACG类方法调用 DigestUtils 的真实调用边
        String usageMethod = queryOne("select caller_full_method from jacg_method_call" +
                " where callee_full_method like 'org.apache.commons.codec.digest.DigestUtils:%'" +
                " and caller_full_method like 'com.adrninistrator%' limit 1");
        Assert.assertNotNull("未找到JACG类对DigestUtils的调用边", usageMethod);
        logger.info("应用入口测试 使用点 {}", usageMethod);

        CompatResultRecord record = genRecord(usageMethod, "org.apache.commons.codec.digest.DigestUtils");
        ReachabilityVerdict verdict = analyze(record);
        // 使用点在应用jar（run_jacg.jar 路径不含/lib/）→ REACHABLE_APP
        Assert.assertEquals(ReachabilityVerdict.VERDICT_REACHABLE_APP, verdict.getVerdict());
        Assert.assertTrue(verdict.getVerdictText().contains("应用代码路径"));
        // 使用点明细：终点类型=应用入口
        Assert.assertFalse(verdict.getUsagePointList().isEmpty());
        Assert.assertTrue("应存在应用入口使用点",
                verdict.getUsagePointList().stream().anyMatch(p -> UsagePointReachability.END_TYPE_APP.equals(p.getEndType())));
    }

    // 框架入口：spring-context 中带 @PostConstruct 的方法调用的类——使用点方法本身带入口注解，判定为框架触发
    @Test
    public void $test3FrameworkEntry() {
        checkFocusedDbReady();

        // 动态发现：spring-context 中带 javax @PostConstruct 注解、且有非JDK被调用方的方法
        List<String> annotatedMethods = queryList(
                "select full_method from jacg_method_annotation where annotation_name in" +
                        " ('javax.annotation.PostConstruct', 'jakarta.annotation.PostConstruct', 'org.springframework.context.annotation.Bean') limit 50");
        Assert.assertFalse("未找到带入口注解的方法", JavaCG2Util.isCollectionEmpty(annotatedMethods));

        String usageMethod = null;
        String usageCalleeClass = null;
        for (String annotatedMethod : annotatedMethods) {
            List<String> calleeList = queryList(
                    "select distinct callee_full_method from jacg_method_call where caller_full_method = ?",
                    annotatedMethod);
            for (String callee : calleeList) {
                String calleeClass = StringUtils.substringBefore(callee, ":");
                if (!calleeClass.startsWith("java.")) {
                    usageMethod = annotatedMethod;
                    usageCalleeClass = calleeClass;
                    break;
                }
            }
            if (usageMethod != null) {
                break;
            }
        }
        Assert.assertNotNull("未找到带注解方法与非JDK被调用方", usageMethod);
        logger.info("框架入口测试 使用点 {} 被调^^ {}", usageMethod, usageCalleeClass);

        CompatResultRecord record = genRecord(usageMethod, usageCalleeClass);
        ReachabilityVerdict verdict = analyze(record);
        // 使用点带入口注解 → REACHABLE_FRAMEWORK
        Assert.assertEquals(ReachabilityVerdict.VERDICT_REACHABLE_FRAMEWORK, verdict.getVerdict());
        Assert.assertTrue(verdict.getVerdictText().contains("框架入口触发"));
        // 终点依据包含注解名
        Assert.assertTrue("应存在框架入口终点的使用点",
                verdict.getUsagePointList().stream()
                        .anyMatch(p -> UsagePointReachability.END_TYPE_FRAMEWORK.equals(p.getEndType())));
    }

    // 零调用方：lib jar 中从未被调用的方法作为使用点——判定静态不可达（按使用点明细校验，单元结论可能被其他使用点影响）
    @Test
    public void $test4ZeroCaller() {
        checkFocusedDbReady();

        // 动态发现：spring-context 中存在但从未作为callee出现、无入口注解、且有非JDK被调用方的方法
        List<String> candidates = queryList(
                "select mi.full_method from jacg_method_info mi join jacg_jar_info ji on mi.jar_num = ji.jar_num" +
                        " where ji.jar_file_name like 'spring-context%'" +
                        " and mi.method_name not in ('<init>', '<clinit>')" +
                        " and not exists (select 1 from jacg_method_call mc where mc.callee_full_method = mi.full_method)" +
                        " limit 100");
        Assert.assertFalse("未找到零调用方候选方法", JavaCG2Util.isCollectionEmpty(candidates));

        String usageMethod = null;
        String usageCalleeClass = null;
        for (String candidate : candidates) {
            // 使用点所属类不能带入口注解（否则框架入口截胡）
            if (classHasEntryAnnotation(candidate)) {
                continue;
            }
            List<String> calleeList = queryList(
                    "select distinct callee_full_method from jacg_method_call where caller_full_method = ?",
                    candidate);
            for (String callee : calleeList) {
                String calleeClass = StringUtils.substringBefore(callee, ":");
                if (!calleeClass.startsWith("java.")) {
                    usageMethod = candidate;
                    usageCalleeClass = calleeClass;
                    break;
                }
            }
            if (usageMethod != null) {
                break;
            }
        }
        Assert.assertNotNull("未找到符合条件的零调用方方法", usageMethod);
        logger.info("零调用方测试 使用点 {} 被调^^ {}", usageMethod, usageCalleeClass);

        CompatResultRecord record = genRecord(usageMethod, usageCalleeClass);
        ReachabilityVerdict verdict = analyze(record);
        // 该使用点明细：终点类型=零调用方（挂靠方法全图无调用方）
        final String targetUsageMethod = usageMethod;
        UsagePointReachability usagePoint = verdict.getUsagePointList().stream()
                .filter(p -> targetUsageMethod.equals(p.getUsageMethod()))
                .findFirst().orElse(null);
        Assert.assertNotNull("使用点应存在", usagePoint);
        Assert.assertEquals(UsagePointReachability.END_TYPE_NO_CALLER, usagePoint.getEndType());
        Assert.assertTrue(usagePoint.getEndEvidence().contains("无调用方"));
    }

    // 使用点未查到：完全不存在的缺失类 → INCONCLUSIVE
    @Test
    public void $test5NoUsagePoint() {
        checkFocusedDbReady();

        CompatResultRecord record = genRecord("com.adrninistrator.jacg.util.JACGUtil", "com.fake.never.Exists");
        ReachabilityVerdict verdict = analyze(record);
        Assert.assertEquals(ReachabilityVerdict.VERDICT_INCONCLUSIVE, verdict.getVerdict());
        Assert.assertTrue("结论应提示使用点未查到", verdict.getVerdictText().contains("静态证据不足"));
        Assert.assertTrue(verdict.getUsagePointList().isEmpty());
    }

    // 动态发现的方法调用边构造记录（真实使用点，声明的缺失类为该调用边的被调方）
    private CompatResultRecord genRecord(String usageMethod, String missingClassName) {
        String usageClass = StringUtils.substringBefore(usageMethod, ":");
        String chain = usageClass + ">" + missingClassName;
        return new CompatResultRecord(usageClass, "", "", "", "", missingClassName, chain, "P2B");
    }

    // 执行可达性判定
    private ReachabilityVerdict analyze(CompatResultRecord record) {
        CompatibilityEvidenceHandler mainDbEvidenceHandler = null;
        FocusedReachabilityAnalyzer analyzer = new FocusedReachabilityAnalyzer(focusedDbOperWrapper, mainDbEvidenceHandler, MAX_DEPTH);
        return analyzer.analyze("P2B|" + StringUtils.substringBefore(record.getChain(), ">") + "|" + record.getEeClassName(),
                Collections.singletonList(record));
    }

    // 检查方法所属类是否带入口注解（唯一类名重复时 simple_class_name 存完整类名，两种形式都查）
    private boolean classHasEntryAnnotation(String method) {
        String className = StringUtils.substringBefore(method, ":");
        String simpleClassName = StringUtils.substringAfterLast(className, ".");
        List<String> annotationList = queryList(
                "select distinct annotation_name from jacg_method_annotation where simple_class_name in (?, ?)",
                simpleClassName, className);
        for (String annotationName : annotationList) {
            if (FrameworkEntryAnnotationEnum.match(annotationName)) {
                return true;
            }
        }
        return false;
    }

    private DbOperWrapper genReadDbOperWrapper() {
        ConfigureWrapper readConfigureWrapper = new ConfigureWrapper(false, null);
        readConfigureWrapper.useEmptyAppNameH2Db();
        readConfigureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_H2_FILE_PATH, FOCUSED_DB_FILE_PATH);
        return DbInitializer.genDbOperWrapper(readConfigureWrapper, false, true, this);
    }

    private void checkFocusedDbReady() {
        Assert.assertTrue("需要先执行 $test1WriteFocusedDb", new File(FOCUSED_DB_FILE_PATH + ".mv.db").isFile());
        if (focusedDbOperWrapper == null) {
            focusedDbOperWrapper = genReadDbOperWrapper();
        }
    }

    private String queryOne(String sql, Object... args) {
        List<String> list = queryList(sql, args);
        return JavaCG2Util.isCollectionEmpty(list) ? null : list.get(0);
    }

    private List<String> queryList(String sql, Object... args) {
        List<String> result = focusedDbOperWrapper.getDbOperator().queryListOneColumn(sql, String.class, args);
        return result == null ? new ArrayList<>() : result;
    }

    private void deleteFileIfExists(String filePath) {
        File file = new File(filePath);
        if (file.exists() && !file.delete()) {
            logger.warn("删除文件失败 {}", file.getAbsolutePath());
        }
    }
}
