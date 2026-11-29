# 1. 静态分析获取Java代码方法调用参数类型或值

## 1.1. 作用

静态分析完成后，可以查询方法调用中参数的类型、实际值（如指定的字符串常量）等信息，用于分析代码中方法调用的参数含义。

## 1.2. 查询方法调用参数信息

使用 `MethodCallInfoHandler.queryObjArgsInfoInMethodCall()` 方法，查询指定方法调用中对象参数的类型与值信息

```java
MethodCallInfoHandler methodCallInfoHandler = new MethodCallInfoHandler(dbOperWrapper);
ObjArgsInfoInMethodCall objArgsInfoInMethodCall = methodCallInfoHandler.queryObjArgsInfoInMethodCall(methodCallId);
```

参数说明：

- methodCallId：方法调用序号（对应 method_call 表的 call_id 列）

返回值为方法调用中对象参数的信息，包含参数类型、参数值等

## 1.3. 查询方法调用中使用的常量

使用 `MethodCallInfoHandler.queryMethodCallInfo()` 方法，查询方法调用的详细信息（包含参数中的常量值）

```java
MethodCallInfoHandler methodCallInfoHandler = new MethodCallInfoHandler(dbOperWrapper);
List<WriteDbData4MethodCallInfo> methodCallInfoList = methodCallInfoHandler.queryMethodCallInfo(methodCallId);
```

返回值为方法调用信息列表，每条记录包含参数序号、参数类型、参数值等

## 1.4. 解析方法调用中的字符串常量

使用 `StringAppendHandler.parseStringAppend4MethodArg()` 方法，解析方法调用中参数的字符串拼接内容

```java
StringAppendHandler stringAppendHandler = new StringAppendHandler(dbOperWrapper);
List<StringAppendParseResult> stringAppendParseResultList =
        stringAppendHandler.parseStringAppend4MethodArg(methodCallId, objArgSeq);
```

参数说明：

- methodCallId：方法调用序号
- objArgSeq：对象参数序号

返回值为字符串拼接解析结果列表

## 1.5. 代码示例

参考 `test.runbycode.handler.methodcall.TestStringAppendHandler`、`test.runbycode.customflow.methodcallargs.handler.CFMCAMethodCallHandler`
