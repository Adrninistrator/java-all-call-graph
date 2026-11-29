# 1. 查找枚举常量使用情况

## 1.1. 作用

静态分析完成后，可以查询枚举常量的字段值、字段值方法返回值，用于分析代码中枚举常量的实际含义与使用场景。

## 1.2. 查询枚举常量的字段值

使用 `EnumsHandler.queryEnumConstantFieldValue()` 方法，查询指定枚举常量的指定字段值

```java
EnumsHandler enumsHandler = new EnumsHandler(dbOperWrapper);
String enumFieldValue = enumsHandler.queryEnumConstantFieldValue(enumClassName, enumConstName, fieldName);
```

参数说明：

- enumClassName：枚举类完整类名
- enumConstName：枚举常量名
- fieldName：字段名

返回值为枚举常量的字段值

## 1.3. 查询枚举常量的字段值方法返回值

使用 `EnumsHandler.queryEnumConstantFieldMethodReturnValue()` 方法，查询指定枚举常量中通过方法返回的字段值

```java
EnumsHandler enumsHandler = new EnumsHandler(dbOperWrapper);
String returnValue = enumsHandler.queryEnumConstantFieldMethodReturnValue(
        enumClassName, enumConstName, enumFullMethod, enumReturnType);
```

参数说明：

- enumClassName：枚举类完整类名
- enumConstName：枚举常量名
- enumFullMethod：枚举中获取字段值的完整方法
- enumReturnType：枚举中获取字段值的方法返回类型

返回值为枚举常量中获取字段值的方法返回值

## 1.4. 代码示例

参考 `test.runbycode.handler.enums.TestEnumsHandler`
