package test.compat;

import com.adrninistrator.jacg.compatibility.AnnotationVisibilityResolver;
import org.junit.Assert;
import org.junit.BeforeClass;
import org.junit.Test;

import java.io.File;
import java.io.FileOutputStream;
import java.io.InputStream;
import java.util.jar.JarEntry;
import java.util.jar.JarOutputStream;

/**
 * T8 注解可见性判定测试（2026-10-24）
 * 使用 test/compat/anno 下的真实编译产物构造临时 jar，覆盖：
 * - RUNTIME 声明注解
 * - CLASS 保留期注解
 * - 方法参数注解
 * - @Repeatable 容器/嵌套注解
 */
public class CompatibilityAnnotationVisibilityTest {

    private static File jarFile;

    @BeforeClass
    public static void buildJar() throws Exception {
        jarFile = File.createTempFile("compat-anno", ".jar");
        jarFile.deleteOnExit();
        String[] classNames = new String[]{
                "test.compat.anno.RuntimeAnno",
                "test.compat.anno.RuntimeAnnos",
                "test.compat.anno.ClassAnno",
                "test.compat.anno.RuntimeAnnotated",
                "test.compat.anno.ClassAnnotated",
                "test.compat.anno.ParamAnnotated",
                "test.compat.anno.NestedAnnotated"
        };
        try (JarOutputStream jarOutputStream = new JarOutputStream(new FileOutputStream(jarFile))) {
            for (String className : classNames) {
                String path = className.replace('.', '/') + ".class";
                InputStream inputStream = Thread.currentThread().getContextClassLoader().getResourceAsStream(path);
                Assert.assertNotNull("测试类未编译: " + path, inputStream);
                jarOutputStream.putNextEntry(new JarEntry(path));
                byte[] buffer = new byte[8192];
                int len;
                while ((len = inputStream.read(buffer)) > 0) {
                    jarOutputStream.write(buffer, 0, len);
                }
                jarOutputStream.closeEntry();
                inputStream.close();
            }
        }
    }

    @Test
    public void testRuntimeAnnotation() {
        Assert.assertEquals("RUNTIME", resolve("test/compat/anno/RuntimeAnnotated.class", "test.compat.anno.RuntimeAnno"));
    }

    @Test
    public void testClassAnnotation() {
        Assert.assertEquals("CLASS", resolve("test/compat/anno/ClassAnnotated.class", "test.compat.anno.ClassAnno"));
    }

    @Test
    public void testParameterAnnotation() {
        Assert.assertEquals("RUNTIME", resolve("test/compat/anno/ParamAnnotated.class", "test.compat.anno.RuntimeAnno"));
    }

    @Test
    public void testRepeatableContainerAnnotation() {
        Assert.assertEquals("RUNTIME", resolve("test/compat/anno/NestedAnnotated.class", "test.compat.anno.RuntimeAnno"));
    }

    private String resolve(String innerPath, String annotationClassName) {
        return AnnotationVisibilityResolver.resolve(jarFile.getAbsolutePath(), innerPath, annotationClassName);
    }
}