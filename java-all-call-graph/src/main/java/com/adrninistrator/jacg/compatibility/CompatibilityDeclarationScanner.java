package com.adrninistrator.jacg.compatibility;

import com.adrninistrator.javacg2.common.JavaCG2Constants;
import com.adrninistrator.javacg2.common.enums.JavaCG2DirEnum;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.BufferedReader;
import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.File;
import java.io.InputStream;
import java.io.InputStreamReader;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Enumeration;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Properties;
import java.util.Set;
import java.util.jar.JarEntry;
import java.util.jar.JarFile;
import java.util.zip.ZipEntry;
import java.util.zip.ZipInputStream;

/**
 * 声明式 SPI / 自动配置扫描（2026-10-23，T14）
 * <p>
 * 扫描参与兼容性检查的 jar 中的静态声明文件，收集"会被容器/框架动态加载"的类：
 * - META-INF/services/*（ServiceLoader，每行一个实现类）
 * - META-INF/spring.factories（Properties，逗号分隔的类名）
 * - META-INF/spring/org.springframework.boot.autoconfigure.AutoConfiguration.imports（每行一个类名）
 * <p>
 * 不追踪反射（Class.forName 动态字符串等）；忽略合并 jar、*-output_javacg2、javacg2_fail_classes。
 *
 * @author adrninistrator
 * @since 1.4.2
 */
public final class CompatibilityDeclarationScanner {

    private static final Logger logger = LoggerFactory.getLogger(CompatibilityDeclarationScanner.class);

    private static final String SERVICES_PREFIX = "META-INF/services/";
    private static final String SPRING_FACTORIES = "META-INF/spring.factories";
    private static final String AUTO_CONFIGURATION_IMPORTS =
            "META-INF/spring/org.springframework.boot.autoconfigure.AutoConfiguration.imports";
    // 内嵌 jar 最大递归深度（Spring Boot fat jar 通常 1 层，留 1 层余量）
    private static final int MAX_NESTED_JAR_DEPTH = 2;

    private CompatibilityDeclarationScanner() {
    }

    /**
     * 扫描配置中指定的 jar/目录，返回声明登记的全部类名
     *
     * @param jarDirList jar/目录路径列表（由调用方从 jar_info 或项目配置获取）
     * @return 声明登记的类名集合（扫描失败返回空集合）
     */
    public static Set<String> scanDeclaredClasses(List<String> jarDirList) {
        Set<String> declaredClassSet = new LinkedHashSet<>();
        if (jarDirList == null || jarDirList.isEmpty()) {
            return declaredClassSet;
        }
        List<File> jarFileList = new ArrayList<>();
        for (String jarDir : jarDirList) {
            collectJarFiles(new File(jarDir), jarFileList);
        }
        for (File jarFile : jarFileList) {
            scanJar(jarFile, declaredClassSet);
        }
        logger.info("声明式SPI/自动配置扫描完成: jar数={}, 登记类数={}", jarFileList.size(), declaredClassSet.size());
        return declaredClassSet;
    }

    private static void collectJarFiles(File file, List<File> jarFileList) {
        if (file == null || !file.exists()) {
            return;
        }
        if (file.isFile()) {
            String fileName = file.getName();
            if (fileName.endsWith(".jar") && !fileName.endsWith(JavaCG2Constants.MERGED_JAR_FLAG)
                    && !fileName.endsWith(JavaCG2Constants.MERGED_FAT_JAR_FLAG)) {
                jarFileList.add(file);
            }
            return;
        }
        File[] subFiles = file.listFiles();
        if (subFiles == null) {
            return;
        }
        for (File subFile : subFiles) {
            if (subFile.isDirectory() && isIgnoredDir(subFile.getName())) {
                continue;
            }
            collectJarFiles(subFile, jarFileList);
        }
    }

    private static boolean isIgnoredDir(String dirName) {
        return JavaCG2DirEnum.IDE_FAIL_CLASSES.getDirName().equals(dirName)
                || dirName.endsWith(JavaCG2Constants.DIR_TAIL_OUTPUT);
    }

    private static void scanJar(File jarFile, Set<String> declaredClassSet) {
        try (JarFile jar = new JarFile(jarFile)) {
            Enumeration<JarEntry> entries = jar.entries();
            while (entries.hasMoreElements()) {
                JarEntry entry = entries.nextElement();
                if (entry.isDirectory()) {
                    continue;
                }
                String entryName = entry.getName();
                if (entryName.endsWith(".jar")) {
                    // Spring Boot fat jar / war：声明文件可能在内嵌 jar（BOOT-INF/lib、WEB-INF/lib）中
                    try (InputStream inputStream = jar.getInputStream(entry)) {
                        scanNestedJar(inputStream, declaredClassSet, 1);
                    }
                } else if (isDeclarationFile(entryName)) {
                    try (InputStream inputStream = jar.getInputStream(entry)) {
                        readDeclarationFile(entryName, inputStream, declaredClassSet);
                    }
                }
            }
        } catch (Exception e) {
            logger.debug("扫描jar声明文件失败: {}", jarFile.getAbsolutePath(), e);
        }
    }

    private static void scanNestedJar(InputStream inputStream, Set<String> declaredClassSet, int depth) throws Exception {
        if (depth > MAX_NESTED_JAR_DEPTH) {
            return;
        }
        try (ZipInputStream zipInputStream = new ZipInputStream(inputStream)) {
            ZipEntry entry;
            while ((entry = zipInputStream.getNextEntry()) != null) {
                if (entry.isDirectory()) {
                    continue;
                }
                String entryName = entry.getName();
                if (entryName.endsWith(".jar")) {
                    ByteArrayOutputStream byteArrayOutputStream = new ByteArrayOutputStream();
                    copy(zipInputStream, byteArrayOutputStream);
                    scanNestedJar(new ByteArrayInputStream(byteArrayOutputStream.toByteArray()), declaredClassSet, depth + 1);
                } else if (isDeclarationFile(entryName)) {
                    readDeclarationFile(entryName, zipInputStream, declaredClassSet);
                }
            }
        }
    }

    private static boolean isDeclarationFile(String entryName) {
        return entryName.startsWith(SERVICES_PREFIX)
                || SPRING_FACTORIES.equals(entryName)
                || AUTO_CONFIGURATION_IMPORTS.equals(entryName);
    }

    private static void readDeclarationFile(String entryName, InputStream inputStream, Set<String> declaredClassSet) throws Exception {
        if (entryName.startsWith(SERVICES_PREFIX)) {
            readServiceFile(entryName, inputStream, declaredClassSet);
        } else if (SPRING_FACTORIES.equals(entryName)) {
            readSpringFactories(inputStream, declaredClassSet);
        } else if (AUTO_CONFIGURATION_IMPORTS.equals(entryName)) {
            readClassListFile(inputStream, declaredClassSet);
        }
    }

    private static void copy(InputStream inputStream, ByteArrayOutputStream outputStream) throws Exception {
        byte[] buffer = new byte[8192];
        int len;
        while ((len = inputStream.read(buffer)) > 0) {
            outputStream.write(buffer, 0, len);
        }
    }

    private static void readServiceFile(String entryName, InputStream inputStream, Set<String> declaredClassSet) throws Exception {
        if (SERVICES_PREFIX.equals(entryName)) {
            return;
        }
        BufferedReader reader = new BufferedReader(new InputStreamReader(inputStream, StandardCharsets.UTF_8));
        String line;
        while ((line = reader.readLine()) != null) {
            addClassName(line, declaredClassSet);
        }
    }

    private static void readSpringFactories(InputStream inputStream, Set<String> declaredClassSet) throws Exception {
        Properties properties = new Properties();
        properties.load(inputStream);
        for (String key : properties.stringPropertyNames()) {
            String value = properties.getProperty(key);
            if (value == null) {
                continue;
            }
            for (String className : value.split(",")) {
                addClassName(className, declaredClassSet);
            }
        }
    }

    private static void readClassListFile(InputStream inputStream, Set<String> declaredClassSet) throws Exception {
        BufferedReader reader = new BufferedReader(new InputStreamReader(inputStream, StandardCharsets.UTF_8));
        String line;
        while ((line = reader.readLine()) != null) {
            addClassName(line, declaredClassSet);
        }
    }

    private static void addClassName(String line, Set<String> declaredClassSet) {
        if (StringUtils.isBlank(line)) {
            return;
        }
        String className = StringUtils.substringBefore(line.trim(), "#").trim();
        // spring.factories 的续行/转义可能带反斜杠
        while (className.startsWith("\\")) {
            className = className.substring(1).trim();
        }
        if (StringUtils.isBlank(className) || className.contains("=") || className.contains(" ")) {
            return;
        }
        declaredClassSet.add(className);
    }
}