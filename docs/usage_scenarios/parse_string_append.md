# 1. 静态分析解析Java代码字符串拼接

## 1.1. 作用

静态分析完成后，可以解析代码中字符串拼接的结果，用于分析代码中拼接生成的 SQL、日志格式、文件路径等内容。

支持解析方法参数中的字符串拼接与方法返回值中的字符串拼接。

## 1.2. 解析方法参数中的字符串拼接

使用 `StringAppendHandler.parseStringAppend4MethodArg()` 方法，解析指定方法调用中参数的字符串拼接

```java
StringAppendHandler stringAppendHandler = new StringAppendHandler(dbOperWrapper);
List<StringAppendParseResult> stringAppendParseResultList =
        stringAppendHandler.parseStringAppend4MethodArg(methodCallId, objArgSeq);
```

参数说明：

- methodCallId：方法调用序号（对应 method_call 表的 call_id 列）
- objArgSeq：对象参数序号

返回值为字符串拼接解析结果列表，每条记录包含拼接的各部分内容（字符串常量、变量名、方法调用等）

## 1.3. 解析方法返回值中的字符串拼接

使用 `StringAppendHandler.parseStringAppend4MethodReturn()` 方法，解析指定方法的返回值中的字符串拼接

```java
StringAppendHandler stringAppendHandler = new StringAppendHandler(dbOperWrapper);
List<StringAppendParseResult> stringAppendParseResultList =
        stringAppendHandler.parseStringAppend4MethodReturn(fullMethod, returnType);
```

参数说明：

- fullMethod：完整方法（类名:方法名(参数类型):返回类型）
- returnType：方法返回类型

返回值同上

## 1.4. 解析结果说明

`StringAppendParseResult` 包含以下主要信息：

- 拼接的字符串常量部分
- 引用的变量名
- 涉及的方法调用信息（调用方法、被调用方法等）

## 1.5. 代码示例

参考 `test.runbycode.handler.methodcall.TestStringAppendHandler`
