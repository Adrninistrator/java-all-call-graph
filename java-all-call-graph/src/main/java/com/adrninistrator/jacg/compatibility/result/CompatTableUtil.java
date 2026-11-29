package com.adrninistrator.jacg.compatibility.result;

import org.apache.commons.lang3.StringUtils;

/**
 * 兼容性结果表格解析工具（2026-11-17）
 * <p>
 * 统一 TSV 表头定位、单元格取值、Markdown 管道表格解析，避免 CompatBaselineResultEnricher
 * 与 server 端 CompatFindingsWriter 各维护一份。
 *
 * @author adrninistrator
 * @date 2026/11/17
 */
public final class CompatTableUtil {

    private CompatTableUtil() {
    }

    public static int findColumn(String[] header, String columnName) {
        if (header == null || StringUtils.isBlank(columnName)) {
            return -1;
        }
        for (int i = 0; i < header.length; i++) {
            if (columnName.equals(header[i])) {
                return i;
            }
        }
        return -1;
    }

    public static String value(String[] columns, int index) {
        return columns == null || index < 0 || index >= columns.length ? "" : columns[index];
    }

    public static int parseInt(String value) {
        try {
            return Integer.parseInt(value);
        } catch (Exception e) {
            return 0;
        }
    }

    /**
     * 解析 Markdown 管道表格行（去掉首尾空单元格并 trim）
     */
    public static String[] parsePipeRow(String line) {
        String[] raw = line.split("\\|", -1);
        int start = raw.length > 0 && raw[0].trim().isEmpty() ? 1 : 0;
        int end = raw.length > start && raw[raw.length - 1].trim().isEmpty() ? raw.length - 1 : raw.length;
        String[] result = new String[Math.max(0, end - start)];
        for (int i = 0; i < result.length; i++) {
            result[i] = raw[start + i].trim();
        }
        return result;
    }
}