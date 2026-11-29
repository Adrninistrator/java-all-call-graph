# 1. 提取带信息的方法调用堆栈

## 1.1. 作用

在生成的方法完整调用链基础上，通过提取器（Extractor）自动提取包含特定信息（如入口方法、指定关键字、业务功能数据等）的调用堆栈，用于快速定位关注的调用路径。

提取器封装了"生成调用链→查找关键字→提取调用堆栈"的完整流程，可直接获得结构化的调用堆栈结果，无需人工逐步操作。

## 1.2. 提取入口方法调用堆栈

使用 `CalleeGraphEntryExtractor.extract()` 方法，生成向上的方法完整调用链，并提取包含 `!entry!` 标志（入口方法）的调用堆栈

```java
CalleeGraphEntryExtractor calleeGraphEntryExtractor = new CalleeGraphEntryExtractor(configureWrapper);
ListWithResult<CalleeExtractedFile> listWithResult = calleeGraphEntryExtractor.extract();
```

返回值说明：

- `ListWithResult<CalleeExtractedFile>`：提取结果列表，每个 `CalleeExtractedFile` 包含调用堆栈文件路径、入口方法信息等

## 1.3. 提取包含指定关键字方法的调用堆栈

使用 `CalleeGraphSPCExtractor`（及子类）方法，生成向上的方法完整调用链，并提取包含指定关键字方法的调用堆栈

```java
// 需先设置关键字
configureWrapper.setOtherConfigList(OtherConfigFileUseListEnum.OCFULE_FIND_STACK_KEYWORD_4EE, "目标方法关键字");
CalleeGraphSPCExtractor calleeGraphSPCExtractor = new CalleeGraphSPCExtractor(configureWrapper);
ListWithResult<CalleeExtractedFile> listWithResult = calleeGraphSPCExtractor.extract();
```

子类支持更特定的提取场景：

- `CalleeGraphSPCFileUploadExtractor`：提取文件上传相关的调用堆栈
- `CalleeGraphSPCFileDownloadExtractor`：提取文件下载相关的调用堆栈

## 1.4. 提取带业务功能数据的调用堆栈

使用 `CalleeGraphEntryExtractor` 在提取入口方法的同时，通过 `MethodCallHandler` 等查询业务功能数据（如 MyBatis 表操作、方法注解等）

## 1.5. 代码示例

参考以下测试类：

- `test.runbycode.extractor.callee.TestExtractCalleeGraphToEntry`（入口方法提取）
- `test.runbycode.extractor.callee.TestExtractCalleeGraphToSPC`（指定关键字提取）
- `test.runbycode.extractor.callee.TestExtractCalleeGraphToSPCFileDownload`（文件下载提取）
- `test.runlocal.local.TestRunExtractor`（本地运行示例）
