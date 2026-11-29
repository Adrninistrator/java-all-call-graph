package com.adrninistrator.jacg.dto.compatibility;

/**
 * 兼容性检查预检错误码（稳定值，供脚本/CI 判定）
 *
 * @author adrninistrator
 * @date 2026/11/17
 */
public final class CompatPreflightCode {

    public static final String PREFLIGHT_NO_JAR = "PREFLIGHT_NO_JAR";
    public static final String PREFLIGHT_HEAP = "PREFLIGHT_HEAP";
    public static final String PREFLIGHT_JDK_ENV = "PREFLIGHT_JDK_ENV";
    public static final String PREFLIGHT_BASELINE = "PREFLIGHT_BASELINE";
    public static final String PREFLIGHT_FOCUS_EXPR = "PREFLIGHT_FOCUS_EXPR";
    public static final String PREFLIGHT_NODB_MODE = "PREFLIGHT_NODB_MODE";
    public static final String PREFLIGHT_CAPABILITY = "PREFLIGHT_CAPABILITY";
    public static final String PREFLIGHT_DB_LOCK = "PREFLIGHT_DB_LOCK";
    public static final String PREFLIGHT_CONTAINER_MISMATCH = "PREFLIGHT_CONTAINER_MISMATCH";

    private CompatPreflightCode() {
    }
}