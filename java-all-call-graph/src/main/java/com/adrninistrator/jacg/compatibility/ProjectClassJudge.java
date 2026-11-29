package com.adrninistrator.jacg.compatibility;

import org.apache.commons.lang3.StringUtils;

/**
 * 项目类/依赖类统一判定（2026-11-08）
 * <p>
 * 表达式已配置时完全由表达式决定；表达式为空时按构建结构判定：
 * - war：classPath 含 WEB-INF/classes/ 视为项目类；内嵌 jar 位于 WEB-INF/lib/ 视为依赖
 * - spring boot：classPath 含 BOOT-INF/classes/ 视为项目类；内嵌 jar 位于 BOOT-INF/lib/ 视为依赖
 * - 目录部署：jar_type=D 视为项目
 * - 自定义 uber jar：其他内嵌 jar 继承外层 jar 判定，避免误判为依赖导致漏报
 * - thin jar：外层路径含 /lib/ 视为依赖，否则项目
 * - fat/shaded jar：无法从路径区分，需通过表达式指定
 *
 * @author adrninistrator
 * @date 2026/11/8
 */
public final class ProjectClassJudge {

    // 与 javacg2 JavaCG2Constants.FILE_KEY_* 保持一致
    public static final String JAR_TYPE_JAR_IN_JAR = "JIJ";
    public static final String JAR_TYPE_DIR = "D";
    public static final String JAR_TYPE_FAT_JAR = "FJ";

    private static final String WEB_INF_CLASSES = "WEB-INF/classes/";
    private static final String BOOT_INF_CLASSES = "BOOT-INF/classes/";
    private static final String WEB_INF_LIB = "WEB-INF/lib/";
    private static final String BOOT_INF_LIB = "BOOT-INF/lib/";

    private ProjectClassJudge() {
    }

    /**
     * 表达式优先判定：表达式已配置时完全由表达式决定；未配置时使用内置结构规则
     */
    public static JarKindEnum judgeJarKindWithExpression(String jarType, String outerJarPath, String innerJarPath,
                                                         String classPath, String className,
                                                         ProjectClassExpression projectClassExpression) {
        if (projectClassExpression != null && projectClassExpression.isConfigured()) {
            Boolean result = projectClassExpression.isProjectClass(jarType, outerJarPath, innerJarPath, classPath, className);
            if (result != null) {
                return result ? JarKindEnum.APP_JAR : JarKindEnum.LIB_JAR;
            }
        }
        return judgeJarKind(jarType, outerJarPath, innerJarPath, classPath);
    }

    /**
     * 按构建结构判定 jar 归属
     */
    public static JarKindEnum judgeJarKind(String jarType, String outerJarPath, String innerJarPath, String classPath) {
        String normalizedOuter = normalize(outerJarPath);
        String normalizedInner = normalize(innerJarPath);
        String normalizedClassPath = normalize(classPath);

        // 1. 容器内项目类目录
        if (isProjectClassPath(normalizedClassPath)) {
            return JarKindEnum.APP_JAR;
        }

        // 2. 标准内嵌依赖目录（war/spring boot 的 WEB-INF/lib、BOOT-INF/lib）
        if (isStandardEmbeddedLib(jarType, normalizedInner)) {
            return JarKindEnum.LIB_JAR;
        }

        // 3. 其他内嵌 jar 继承外层 jar 判定（宁宽勿漏）
        if (JAR_TYPE_JAR_IN_JAR.equals(jarType)) {
            return judgeByPath(normalizedOuter);
        }

        // 4. 目录输入视为项目；FJ（合并 fat jar 产物）无法从路径区分
        if (JAR_TYPE_DIR.equals(jarType)) {
            return JarKindEnum.APP_JAR;
        }
        if (JAR_TYPE_FAT_JAR.equals(jarType)) {
            return JarKindEnum.UNKNOWN;
        }

        // 5. 外层路径启发式
        return judgeByPath(normalizedOuter);
    }

    /**
     * 类路径是否位于 war/spring boot 的项目类目录
     */
    public static boolean isProjectClassPath(String classPath) {
        String normalized = normalize(classPath);
        return normalized.contains(WEB_INF_CLASSES) || normalized.contains(BOOT_INF_CLASSES);
    }

    /**
     * 是否标准内嵌依赖目录（WEB-INF/lib、BOOT-INF/lib）
     */
    public static boolean isStandardEmbeddedLib(String jarType, String innerJarPath) {
        if (!JAR_TYPE_JAR_IN_JAR.equals(jarType)) {
            return false;
        }
        String normalized = normalize(innerJarPath);
        return normalized.startsWith(WEB_INF_LIB) || normalized.startsWith(BOOT_INF_LIB);
    }

    /**
     * 按 jar 路径的 /lib/ 启发式判定
     */
    public static JarKindEnum judgeByPath(String jarPath) {
        String normalized = normalize(jarPath);
        if (StringUtils.isBlank(normalized)) {
            return JarKindEnum.UNKNOWN;
        }
        return normalized.contains("/lib/") ? JarKindEnum.LIB_JAR : JarKindEnum.APP_JAR;
    }

    private static String normalize(String path) {
        return path == null ? "" : path.replace('\\', '/');
    }
}