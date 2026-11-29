package test.compat;

import com.adrninistrator.jacg.compatibility.CompatibilityDeclarationScanner;
import org.junit.Assert;
import org.junit.Test;

import java.io.ByteArrayOutputStream;
import java.io.File;
import java.io.FileOutputStream;
import java.nio.charset.StandardCharsets;
import java.util.Collections;
import java.util.Set;
import java.util.jar.JarEntry;
import java.util.jar.JarOutputStream;
import java.util.zip.ZipOutputStream;

/**
 * T14 声明式 SPI / 自动配置扫描测试（2026-10-24）
 * 构造 fat jar：外层 + BOOT-INF/lib 内嵌 jar，验证三类声明文件都能被扫描到。
 */
public class CompatibilityDeclarationScannerTest {

    @Test
    public void testScanTopLevelAndNestedJar() throws Exception {
        byte[] innerJar = buildJar(new String[][]{
                {"META-INF/services/com.foo.Service", "com.foo.Impl\n"},
                {"META-INF/spring.factories",
                        "org.springframework.boot.autoconfigure.EnableAutoConfiguration=com.foo.AutoConfig\n"},
                {"META-INF/spring/org.springframework.boot.autoconfigure.AutoConfiguration.imports",
                        "com.foo.ImportConfig\n"}
        });
        File outerJar = File.createTempFile("compat-fat", ".jar");
        outerJar.deleteOnExit();
        try (JarOutputStream jarOutputStream = new JarOutputStream(new FileOutputStream(outerJar))) {
            addEntry(jarOutputStream, "BOOT-INF/lib/inner.jar", innerJar);
            addEntry(jarOutputStream, "META-INF/services/com.foo.TopService",
                    "com.foo.TopImpl\n".getBytes(StandardCharsets.UTF_8));
        }

        Set<String> declaredClassSet = CompatibilityDeclarationScanner.scanDeclaredClasses(
                Collections.singletonList(outerJar.getAbsolutePath()));
        Assert.assertTrue(declaredClassSet.toString(), declaredClassSet.contains("com.foo.Impl"));
        Assert.assertTrue(declaredClassSet.toString(), declaredClassSet.contains("com.foo.AutoConfig"));
        Assert.assertTrue(declaredClassSet.toString(), declaredClassSet.contains("com.foo.ImportConfig"));
        Assert.assertTrue(declaredClassSet.toString(), declaredClassSet.contains("com.foo.TopImpl"));
    }

    private byte[] buildJar(String[][] entries) throws Exception {
        ByteArrayOutputStream byteArrayOutputStream = new ByteArrayOutputStream();
        try (JarOutputStream jarOutputStream = new JarOutputStream(byteArrayOutputStream)) {
            for (String[] entry : entries) {
                addEntry(jarOutputStream, entry[0], entry[1].getBytes(StandardCharsets.UTF_8));
            }
        }
        return byteArrayOutputStream.toByteArray();
    }

    private void addEntry(ZipOutputStream zipOutputStream, String name, byte[] content) throws Exception {
        zipOutputStream.putNextEntry(new JarEntry(name));
        zipOutputStream.write(content);
        zipOutputStream.closeEntry();
    }
}