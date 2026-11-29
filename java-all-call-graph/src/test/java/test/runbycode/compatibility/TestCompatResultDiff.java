package test.runbycode.compatibility;

import com.adrninistrator.jacg.compatibility.diff.CompatDiffResult;
import com.adrninistrator.jacg.compatibility.diff.CompatDiffSection;
import com.adrninistrator.jacg.compatibility.diff.CompatResultDiff;
import org.junit.Assert;
import org.junit.Test;
import org.junit.runner.RunWith;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import test.runbycode.junit.JUnit4ClassRunnerSortMethod;

import java.io.File;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.util.Arrays;

/**
 * 兼容性检查两期结果对比（CompatResultDiff）的测试
 * 构造最小格式的两期结果文件（列数与真实结果文件头一致），验证对比语义：
 * 噪音降级转移守恒（b.2移至b.3不产生差异，键不含记录类型列）、类级增减、目录类型识别
 *
 * @author adrninistrator
 * @date 2026/10/18
 */
@RunWith(JUnit4ClassRunnerSortMethod.class)
public class TestCompatResultDiff {

    private static final Logger logger = LoggerFactory.getLogger(TestCompatResultDiff.class);

    // 与真实结果文件一致的列数（值内容仅需保证键列非空）
    private static final int METHOD_COLUMN_NUM = 16;
    private static final int FIELD_COLUMN_NUM = 14;
    private static final int CLASS_COLUMN_NUM = 8;

    /*
        方法级噪音降级转移守恒：旧期b.2含记录A、B；新期b.2只含A，B降级到b.3（记录类型文本已改写）
        以调用边为键（不含记录类型列），两期键集合一致，added=0/removed=0
     */
    @Test
    public void testMethodNoiseDowngradeConservation() throws IOException {
        File oldDir = createTempDir("compat_diff_old");
        File newDir = createTempDir("compat_diff_new");
        try {
            // 旧期：b.2含A、B两条
            writeMethodFile(oldDir, "b.2",
                    methodRecord("未找到被调用方法", "a.b.Caller1:m1()", "a.b.Miss1:method1()"),
                    methodRecord("未找到被调用方法", "a.b.Caller2:m2()", "a.b.Miss2:method2()"));
            // 新期：b.2只含A，B降级到b.3（类型文本为长描述）
            writeMethodFile(newDir, "b.2",
                    methodRecord("未找到被调用方法", "a.b.Caller1:m1()", "a.b.Miss1:method1()"));
            writeMethodFile(newDir, "b.3",
                    methodRecord("被调用方法存在桥接签名差异（同类同名方法: a.b.Miss2:method2(String):void）",
                            "a.b.Caller2:m2()", "a.b.Miss2:method2()"));

            CompatDiffResult result = CompatResultDiff.diff(oldDir.getAbsolutePath(), newDir.getAbsolutePath());
            CompatDiffSection methodSection = result.getMethodSection();
            Assert.assertNotNull(methodSection);
            Assert.assertEquals(2, methodSection.getOldRecordNum());
            Assert.assertEquals(2, methodSection.getNewRecordNum());
            Assert.assertEquals(0, methodSection.getAddedNum());
            Assert.assertEquals(0, methodSection.getRemovedNum());
            Assert.assertEquals(2, methodSection.getUnchangedNum());
            logger.info("方法级噪音降级转移守恒验证通过: old={}, new={}, added={}, removed={}",
                    methodSection.getOldRecordNum(), methodSection.getNewRecordNum(),
                    methodSection.getAddedNum(), methodSection.getRemovedNum());
        } finally {
            deleteRecursively(oldDir);
            deleteRecursively(newDir);
        }
    }

    /*
        方法级真实回归：新期新增一条记录（新缺失方法调用边），应报告added=1
     */
    @Test
    public void testMethodRegression() throws IOException {
        File oldDir = createTempDir("compat_diff_reg_old");
        File newDir = createTempDir("compat_diff_reg_new");
        try {
            writeMethodFile(oldDir, "b.2",
                    methodRecord("未找到被调用方法", "a.b.Caller1:m1()", "a.b.Miss1:method1()"));
            writeMethodFile(newDir, "b.2",
                    methodRecord("未找到被调用方法", "a.b.Caller1:m1()", "a.b.Miss1:method1()"),
                    methodRecord("未找到被调用方法", "a.b.Caller1:m1()", "a.b.NewMiss:method9()"));

            CompatDiffResult result = CompatResultDiff.diff(oldDir.getAbsolutePath(), newDir.getAbsolutePath());
            CompatDiffSection methodSection = result.getMethodSection();
            Assert.assertEquals(1, methodSection.getOldRecordNum());
            Assert.assertEquals(2, methodSection.getNewRecordNum());
            Assert.assertEquals(1, methodSection.getAddedNum());
            Assert.assertEquals(0, methodSection.getRemovedNum());
            Assert.assertEquals(1, methodSection.getAddedSamples().size());
            Assert.assertTrue(methodSection.getAddedSamples().get(0).contains("a.b.NewMiss:method9()"));
        } finally {
            deleteRecursively(oldDir);
            deleteRecursively(newDir);
        }
    }

    /*
        类级对比：新增（新有旧无）与消失（旧有新无）
     */
    @Test
    public void testClassLevelDiff() throws IOException {
        File oldDir = createTempDir("compat_diff_cls_old");
        File newDir = createTempDir("compat_diff_cls_new");
        try {
            writeClassFile(oldDir,
                    classRecord("a.b.c.Ref1", "a.b.c.Miss1"),
                    classRecord("a.b.c.Ref2", "a.b.c.Miss2"));
            writeClassFile(newDir,
                    classRecord("a.b.c.Ref1", "a.b.c.Miss1"),
                    classRecord("a.b.d.Ref3", "a.b.d.Miss3"));

            CompatDiffResult result = CompatResultDiff.diff(oldDir.getAbsolutePath(), newDir.getAbsolutePath());
            CompatDiffSection classSection = result.getClassSection();
            Assert.assertNotNull(classSection);
            Assert.assertEquals(2, classSection.getOldRecordNum());
            Assert.assertEquals(2, classSection.getNewRecordNum());
            Assert.assertEquals(1, classSection.getAddedNum());
            Assert.assertEquals(1, classSection.getRemovedNum());
            // 按缺失根包聚合（包名前3段）：a.b.d新增1
            Assert.assertEquals(Integer.valueOf(1), classSection.getAddedByRoot().get("a.b.d"));
            Assert.assertEquals(Integer.valueOf(1), classSection.getRemovedByRoot().get("a.b.c"));
            Assert.assertNull(result.getMethodSection());
        } finally {
            deleteRecursively(oldDir);
            deleteRecursively(newDir);
        }
    }

    /*
        目录类型不一致报错：一期类级目录、一期方法级目录
     */
    @Test
    public void testMixedDirTypeRejected() throws IOException {
        File classDir = createTempDir("compat_diff_mixed_cls");
        File methodDir = createTempDir("compat_diff_mixed_m");
        try {
            writeClassFile(classDir, classRecord("a.b.Ref1", "a.b.Miss1"));
            writeMethodFile(methodDir, "b.2",
                    methodRecord("未找到被调用方法", "a.b.Caller1:m1()", "a.b.Miss1:method1()"));
            try {
                CompatResultDiff.diff(classDir.getAbsolutePath(), methodDir.getAbsolutePath());
                Assert.fail("目录类型不一致应报错");
            } catch (IllegalArgumentException e) {
                logger.info("目录类型不一致报错验证通过: {}", e.getMessage());
            }
        } finally {
            deleteRecursively(classDir);
            deleteRecursively(methodDir);
        }
    }

    /*
        字段级对比：c.2+c.3合并，噪音降级转移守恒
     */
    @Test
    public void testFieldLevelDiff() throws IOException {
        File oldDir = createTempDir("compat_diff_f_old");
        File newDir = createTempDir("compat_diff_f_new");
        try {
            // 两期都有b.2空文件（进入方法级目录识别），字段记录在c.2/c.3
            writeMethodFile(oldDir, "b.2", methodRecord("未找到被调用方法", "a.b.C1:m1()", "a.b.M1:mm()"));
            writeMethodFile(newDir, "b.2", methodRecord("未找到被调用方法", "a.b.C1:m1()", "a.b.M1:mm()"));
            // 旧期c.2含F1、F2；新期c.2只含F1，F2降级c.3（类型文本改写）
            writeFieldFile(oldDir, "c.2",
                    fieldRecord("未找到被使用的字段", "a.b.Use1:u1()", "a.b.F1", "field1"),
                    fieldRecord("未找到被使用的字段", "a.b.Use2:u2()", "a.b.F2", "field2"));
            writeFieldFile(newDir, "c.2",
                    fieldRecord("未找到被使用的字段", "a.b.Use1:u1()", "a.b.F1", "field1"));
            writeFieldFile(newDir, "c.3",
                    fieldRecord("被使用字段为编译期常量疑似", "a.b.Use2:u2()", "a.b.F2", "field2"));

            CompatDiffResult result = CompatResultDiff.diff(oldDir.getAbsolutePath(), newDir.getAbsolutePath());
            CompatDiffSection fieldSection = result.getFieldSection();
            Assert.assertNotNull(fieldSection);
            Assert.assertEquals(2, fieldSection.getOldRecordNum());
            Assert.assertEquals(2, fieldSection.getNewRecordNum());
            Assert.assertEquals(0, fieldSection.getAddedNum());
            Assert.assertEquals(0, fieldSection.getRemovedNum());
        } finally {
            deleteRecursively(oldDir);
            deleteRecursively(newDir);
        }
    }

    // ==================== 辅助方法 ====================

    // 生成方法级结果行（16列：列1=调用方法，列8=被调用方法）
    private String methodRecord(String recordType, String callerMethod, String calleeMethod) {
        String[] columns = new String[METHOD_COLUMN_NUM];
        Arrays.fill(columns, "");
        columns[0] = recordType;
        columns[1] = callerMethod;
        columns[2] = "void";
        columns[3] = callerMethod.substring(0, callerMethod.lastIndexOf(':'));
        columns[8] = calleeMethod;
        return String.join("\t", columns);
    }

    // 生成字段级结果行（14列：列1=使用字段的方法，列8=字段名，列9=字段所在类）
    private String fieldRecord(String recordType, String useMethod, String fieldClass, String fieldName) {
        String[] columns = new String[FIELD_COLUMN_NUM];
        Arrays.fill(columns, "");
        columns[0] = recordType;
        columns[1] = useMethod;
        columns[8] = fieldName;
        columns[9] = fieldClass;
        return String.join("\t", columns);
    }

    // 生成类级结果行（8列：列0=引用类，列5=缺失类）
    private String classRecord(String erClass, String eeClass) {
        String[] columns = new String[CLASS_COLUMN_NUM];
        Arrays.fill(columns, "");
        columns[0] = erClass;
        columns[5] = eeClass;
        return String.join("\t", columns);
    }

    private void writeMethodFile(File dir, String filePrefix, String... records) throws IOException {
        String fileName;
        if ("b.2".equals(filePrefix)) {
            fileName = "b.2.被调用方法存在问题_全量.md";
        } else {
            fileName = "b.3.被调用方法为编译器产物_全量.md";
        }
        writeFile(dir, fileName, records);
    }

    private void writeFieldFile(File dir, String filePrefix, String... records) throws IOException {
        String fileName;
        if ("c.2".equals(filePrefix)) {
            fileName = "c.2.被使用字段存在问题.md";
        } else {
            fileName = "c.3.被使用字段为编译期常量疑似.md";
        }
        writeFile(dir, fileName, records);
    }

    private void writeClassFile(File dir, String... records) throws IOException {
        writeFile(dir, "1.被引用的不存在的类信息_全量.md", records);
    }

    private void writeFile(File dir, String fileName, String... records) throws IOException {
        File file = new File(dir, fileName);
        StringBuilder sb = new StringBuilder();
        sb.append("记录类型\t列1\t列2\t列3\t列4\t列5\t列6\t列7\t列8\t列9\t列10\t列11\t列12\t列13\t列14\t列15").append("\n");
        for (String record : records) {
            sb.append(record).append("\n");
        }
        Files.write(file.toPath(), sb.toString().getBytes(StandardCharsets.UTF_8));
    }

    private File createTempDir(String prefix) throws IOException {
        File dir = Files.createTempDirectory(prefix).toFile();
        Assert.assertTrue(dir.isDirectory());
        return dir;
    }

    private void deleteRecursively(File dir) {
        if (dir == null || !dir.exists()) {
            return;
        }
        File[] files = dir.listFiles();
        if (files != null) {
            for (File file : files) {
                if (file.isDirectory()) {
                    deleteRecursively(file);
                } else {
                    Assert.assertTrue(file.delete());
                }
            }
        }
        Assert.assertTrue(dir.delete());
    }
}
