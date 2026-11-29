package com.adrninistrator.jacg.dto.compatibility;

/**
 * 旧包字段签名（类名 + 字段名 + 字段类型）
 *
 * @author adrninistrator
 * @date 2026/11/16
 */
public class FieldSignature {

    private final String className;
    private final String fieldName;
    private final String fieldType;

    public FieldSignature(String className, String fieldName, String fieldType) {
        this.className = className;
        this.fieldName = fieldName;
        this.fieldType = fieldType;
    }

    public String getClassName() {
        return className;
    }

    public String getFieldName() {
        return fieldName;
    }

    public String getFieldType() {
        return fieldType;
    }
}