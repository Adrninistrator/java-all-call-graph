package com.adrninistrator.jacg.dto.compatibility;

import java.util.LinkedHashMap;
import java.util.Map;

/**
 * @author adrninistrator
 * @date 2026/8/16
 * @description: 兼容性检查执行前体检的检查项结果
 */
public class CompatPreflightCheckItem {

    /**
     * 检查项状态
     */
    public enum StatusEnum {
        // 通过
        PASS,
        // 警告（不阻断执行，需要人工确认）
        WARN,
        // 失败（阻断执行，必须先修复）
        FAIL
    }

    // 检查项名称
    private final String item;

    // 检查项状态
    private final StatusEnum status;

    // 稳定错误码（PASS 时可为空）
    private final String code;

    // 详情（实际检测到的情况）
    private final String detail;

    // 建议（状态非 PASS 时的修复建议）
    private final String suggestion;

    private CompatPreflightCheckItem(String item, StatusEnum status, String code, String detail, String suggestion) {
        this.item = item;
        this.status = status;
        this.code = code == null ? "" : code;
        this.detail = detail;
        this.suggestion = suggestion;
    }

    public static CompatPreflightCheckItem pass(String item, String detail) {
        return new CompatPreflightCheckItem(item, StatusEnum.PASS, "", detail, "");
    }

    public static CompatPreflightCheckItem pass(String item, String code, String detail) {
        return new CompatPreflightCheckItem(item, StatusEnum.PASS, code, detail, "");
    }

    public static CompatPreflightCheckItem warn(String item, String detail, String suggestion) {
        return new CompatPreflightCheckItem(item, StatusEnum.WARN, "", detail, suggestion);
    }

    public static CompatPreflightCheckItem warn(String item, String code, String detail, String suggestion) {
        return new CompatPreflightCheckItem(item, StatusEnum.WARN, code, detail, suggestion);
    }

    public static CompatPreflightCheckItem fail(String item, String detail, String suggestion) {
        return new CompatPreflightCheckItem(item, StatusEnum.FAIL, "", detail, suggestion);
    }

    public static CompatPreflightCheckItem fail(String item, String code, String detail, String suggestion) {
        return new CompatPreflightCheckItem(item, StatusEnum.FAIL, code, detail, suggestion);
    }

    public String getItem() {
        return item;
    }

    public StatusEnum getStatus() {
        return status;
    }

    public String getCode() {
        return code;
    }

    public String getDetail() {
        return detail;
    }

    public String getSuggestion() {
        return suggestion;
    }

    /**
     * 结构化输出（供 MCP/JSON 返回）
     */
    public Map<String, Object> toMap() {
        Map<String, Object> map = new LinkedHashMap<>();
        map.put("item", item);
        map.put("status", status.name());
        map.put("code", code);
        map.put("detail", detail);
        map.put("suggestion", suggestion);
        return map;
    }

    @Override
    public String toString() {
        String codeText = code.isEmpty() ? "" : "[" + code + "] ";
        return "[" + status + "] " + codeText + item + " - " + detail + (suggestion.isEmpty() ? "" : "（建议：" + suggestion + "）");
    }
}
