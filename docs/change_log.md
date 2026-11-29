# 1. 更新说明

## 1.1. (0.6.3)

### 1.1.1. 支持使用本地文件数据库

支持使用本地文件形式的 H2 数据库，可不依赖外部的其他数据库，可在无法连接其他数据库（如 MySQL）的环境中运行

H2 数据库使用说明可参考 [https://blog.csdn.net/a82514921/article/details/108029222](https://blog.csdn.net/a82514921/article/details/108029222)

本工具生成的 H2 数据库中，schema 为“jacg”

### 1.1.2. 支持对目录进行处理

除了支持对 jar/war 包进行处理外，也支持对目录中的 class、jar/war 文件进行处理

支持指定一个或多个 jar/war 包，或一个或多个目录，或 jar/war 包与目录混合进行处理

该功能在 java-callgraph2 中实现，通过本工具的 config.properties 配置文件中的 call.graph.jar.list 参数进行配置

可参考 [https://github.com/Adrninistrator/java-callgraph2](https://github.com/Adrninistrator/java-callgraph2)

### 1.1.3. 支持插件功能

提供用于生成 Java 方法 UML 时序图的插件功能

## 1.2. (0.6.7)

### 1.2.1. 增加及修改的配置文件

|增加或修改文件|文件路径|文件作用|
|---|---|---|
|增加|resources/_jacg_extensions/method_annotation_handler.properties|定义用于对方法上的注解进行处理的类完整类名|
|增加|resources/_jacg_sql/class_annotation.sql|用于保存类上的注解信息数据库表|
|修改|resources/_jacg_sql/method_annotation.sql|增加了保存注解属性的字段|

### 1.2.2. 提供处理方法上的注解信息的插件功能

在 method_annotation_handler.properties 配置文件中，可以定义用于对方法上的注解进行处理的类完整类名，该文件每行指定一项配置，可指定多行

对方法上的注解进行处理的类需要继承自 com.adrninistrator.jacg.extensions.annotation_handler.AbstractAnnotationHandler，并实现以下方法

|方法名|方法作用|
|---|---|
|checkHandleAnnotation|判断当前类是否处理对应的注解|
|handleAnnotation|返回方法上的注解处理后的结果|

本工具在生成方法完整调用链时，会先遍历 method_annotation_handler.properties 配置文件中指定所有的 AbstractAnnotationHandler 子类，即对方法上的注解进行处理的类，调用 checkHandleAnnotation 判断当前类是否会处理的注解，若是则调用 handleAnnotation 方法获取处理后的注解信息

最后会调用默认的方法注解处理类 com.adrninistrator.jacg.extensions.annotation_handler.DefaultAnnotationHandler 进行处理，该类会处理所有的注解，生成的注解信息格式为“@注解类名”，例如“@org.aspectj.lang.annotation.Around”

`假如一个方法上存在多个注解，则每个注解的信息会按照注解类名升序排序后，依次拼接在方法信息后`

DefaultAnnotationHandler 类不需要在 method_annotation_handler.properties 配置文件中指定

### 1.2.3. 支持显示 Spring MVC 的@RequestMapping 等注解中的路径信息

本工具提供了获取 Spring MVC 的@RequestMapping 等注解中的路径信息的处理类，为 com.adrninistrator.jacg.extensions.annotation_handler.SpringMvcRequestMappingHandler，该类已在 method_annotation_handler.properties 配置文件中指定

SpringMvcRequestMappingHandler 类会获取类及方法上的@RequestMapping 注解（或包含了该注解的其他注解）的路径信息，生成的注解信息格式为“@注解类名 ("/类注解中的 path/方法注解中的 path")”

```java
@Controller
@RequestMapping("test")
public class TestController {

    @RequestMapping(value = "test1", method = RequestMethod.POST)
    public void test1() {
        logger.info("");
    }
}
```

例如存在以上方法，则在生成的向上方法完整调用链中，TestController.test1() 方法及相关的注解信息输出内容如下：

```
[0]#org.slf4j.Logger:info
[1]#  com.test.controller.TestController:test1@org.springframework.web.bind.annotation.RequestMapping("/test/test1")	(TestController:57)	!entry!
```

```java
@RestController
@RequestMapping("testrest2")
public class TestRest2Controller {

    @PostMapping(value = "post")
    @TestAttributeAnnotation
    public String post(HttpServletRequest httpRequest, @RequestBody final String req) {
        logger.info("");
    }
}
```

例如存在以上方法，则在生成的向上方法完整调用链中，TestRest2Controller.post() 方法及相关的注解信息输出内容如下：

```
[0]#org.slf4j.Logger:info
[1]#  com.test.controller.TestRest2Controller:post@com.test.common.annotation.TestAttributeAnnotation@org.springframework.web.bind.annotation.PostMapping("/testrest2/post")	(TestRest2Controller:42)	!entry!
```

## 1.3. (0.7.0)

支持通过 Java 代码对参数配置进行设置，可覆盖配置文件中的参数（或仅使用 Java 代码中设置的参数，不使用配置文件中的参数）

可通过以下类的方法对参数配置进行设置

```java
com.adrninistrator.jacg.conf.ConfigureWrapper
```

在执行释放到项目中的 test.jacg 包中的入口类（如 TestRunnerWriteDb），或执行 jar 包中 com.adrninistrator.jacg.runner 包中的入口类（如 RunnerWriteDb）之前，需要先调用 ConfigureWrapper 类的方法设置参数配置

以下可参考`test.run_by_code`包中的测试代码，在`TestRunByCodeBase`类中调用了 ConfigureWrapper 类的方法

### 1.3.1. 设置_jacg_config/config.properties 配置文件参数

```java
ConfigureWrapper.addConfig(ConfigKeyEnum configKeyEnum, String value);
```

`对于 app.name 参数，在以上方法中会将参数值中的-替换为_`

ConfigKeyEnum 枚举类中定义了_jacg_config/config.properties 配置文件中的参数 key

通过 value 参数指定需要设置的参数值

示例如下：

```java
ConfigureWrapper.addConfig(ConfigKeyEnum.CKE_APPNAME, "test_rbc");
```

### 1.3.2. 设置_jacg_config、_jacg_extensions 目录配置文件参数

```java
ConfigureWrapper.addOtherConfigSet(OtherConfigFileUseSetEnum otherConfigFileUseSetEnum, Set<String> configSet);
```

OtherConfigFileUseSetEnum 枚举类中定义了_jacg_config 目录中其他配置文件的文件名，以及_jacg_extensions 目录中的配置文件名

通过 configSet 参数指定需要设置的 Set 类型的参数值

示例如下：

```java
ConfigureWrapper.addOtherConfigSet(OtherConfigFileUseSetEnum.OCFUSE_IN_ALLOWED_CLASS_PREFIX, new HashSet<>(Arrays.asList(
        "test.call_graph.method_call",
        "test.call_graph.argument",
        "java.")));
```

### 1.3.3. 设置_jacg_find_keyword 目录配置文件参数

```java
ConfigureWrapper.addOtherConfigList(OtherConfigFileUseListEnum otherConfigFileUseListEnum, List<String> configList);
```

OtherConfigFileUseListEnum 枚举类中定义了_jacg_find_keyword 目录中配置文件的文件名

通过 configList 参数指定需要设置的 List 类型的参数值

示例如下：

```java
ConfigureWrapper.addOtherConfigList(OtherConfigFileUseListEnum.OCFULE_FIND_KEYWORD_4CALLEE, Arrays.asList("!entry!", "<init>"));
```

## 1.4. (0.7.1)

- 支持人工添加缺失的方法调用关系（定制化代码开发）

请查看 [extensions.md](extensions.md)，搜索“人工添加缺失的方法调用关系（定制化代码开发）”

## 1.5. (0.7.3)

### 1.5.1. 增加的配置文件

|文件路径|文件作用|
|---|---|
|resources/_jacg_sql/method_line_number.sql|方法代码行号信息表|

### 1.5.2. 支持指定方法名称生成向上方法完整调用链

在`_jacg_config/o_g4callee_class_name.properties`配置文件中，支持指定类名+方法名前缀，代表需要处理指定类的对应方法

格式如下：

```
[类名]:[方法名]
[类名]:[方法名+参数]
```

示例如下：

```
Test1:test
Test1:test(
Test1:test(java.lang.String)
```

配置文件`_jacg_config/config.properties`中的参数`gen.upwards.methods.file`不再使用

### 1.5.3. 支持指定代码行号生成向上方法完整调用链

在`_jacg_config/o_g4callee_class_name.properties`配置文件中，支持指定类名+代码行号，代表需要处理指定类的对应方法

格式如下：

```
[类名]:[代码行号]
```

[代码行号] 可指定某个方法对应的任意代码行号，如 C:f1() 方法代码起止行号范围为 [100,203]，则可指定以上范围的任意数字代表需要处理 C:f1() 方法

示例如下：

```
Test1:234
```

### 1.5.4. 支持指定代码行号生成向下方法完整调用链

在`_jacg_config/o_g4caller_entry_method.properties`配置文件中，支持指定类名+代码行号，代表需要处理指定类的对应方法

说明同上

### 1.5.5. 生成配置文件中的任务信息与结果文件的映射关系

每次生成方法完整调用链后，会在本次生成的目录中创建_mapping.txt 文件，在该文件中记录了配置文件中的任务信息与结果文件的映射关系

该文件内容包含两列，以“\t”进行分隔，第 1 列为配置文件中指定的任务信息，第 2 列为生成结果文件路径，内容如下所示：

```
# 配置文件中指定的任务信息	生成结果文件路径
DbOperator:batchInsert(	_jacg_o_ee\20220505-211209.427\methods\DbOperator@batchInsert@PVuwu2XS1Fvxj_FQA1Ekog#056.txt
DbOperator:getInstance(	_jacg_o_ee\20220505-211209.427\methods\DbOperator@getInstance@Fg85cQ0J0brkEXpMPCoHUA#037.txt
DbOperator:268	_jacg_o_ee\20220505-211209.427\methods\DbOperator@batchInsert@PVuwu2XS1Fvxj_FQA1Ekog#056.txt
DbOperator:close(java.sql.Connection,java.sql.PreparedStatement)	_jacg_o_ee\20220505-211209.427\methods\DbOperator@close@9e5dsbPVD8648nV8on9Efw#05f.txt

RunnerGenAllGraph4Callee:101 101-101	_jacg_o_er\20220505-211230.131\RunnerGenAllGraph4Callee@doOperate@HommTjLUWABHR5l7RkDZkQ#043@101-101.txt
RunnerGenAllGraph4Callee:doOperate	_jacg_o_er\20220505-211230.131\RunnerGenAllGraph4Callee@doOperate@HommTjLUWABHR5l7RkDZkQ#043.txt
```

以上文件仅包含成功生成了调用链的任务及结果文件信息

假如在生成向上方法完整调用链时，在配置文件中指定了生成某个类的全部方法的调用链，也不会出现在以上文件中

## 1.6. (0.7.4)

生成向下方法完整调用链的配置文件`_jacg_config/o_g4caller_entry_method.properties`中，支持指定类名，代表需要处理对应类的所有方法

## 1.7. (0.7.5)

修复处理类或方法上注解信息时的 bug

## 1.8. (0.7.7)

- 支持指定生成向下的调用链时是否忽略出现多次的被调用方法

该参数在以前的版本（0.6.0）已添加，但未进行说明

在配置文件`_jacg_config/o_g4caller_entry_method.properties`中增加了参数`ignore.dup.callee.in.one.caller`

生成向下的调用链时，在一个调用方法中出现多次的被调用方法（包含自定义数据），是否需要忽略，值为 true/false

仅当开关为开时会忽略

默认值为关

- 支持不释放配置文件

尝试读取 jar 包中的配置文件，相关的配置文件可以不释放到项目中，可以通过 Java 代码对配置参数进行设置（进行二次开发时可能需要使用）

- 支持指定存在多个实现类时是否当前文件中继续生成调用链

在配置文件`_jacg_config/o_g4caller_entry_method.properties`中增加了参数`multi.impl.gen.in.current.file`

生成向下的调用链时，若接口或父类存在多个实现类或子类，对于接口或父类方法调用多个实现类或子类方法的调用关系，是否需要在当前文件中继续生成，值为 true/false

当开关为开时，以上调用关系会在当前文件中继续生成

当开关为关时，以上调用关系会在单独的目录中生成，目录名格式为“[接口或父类名]@[方法名]@[完整方法名 HASH+长度]”，文件名格式为“[实现类或子类名]@[方法名]@[完整方法名 HASH+长度].txt”；原始方法完整调用链对应的文件中，会记录当前方法调用接口或父类方法的调用关系，使用特殊的标记，格式为“!ext_data!JUMP_MULTI_IMPL@[接口或父类名]@[方法名]@[完整方法名 HASH+长度]”

默认值为开

例如 TestMulti.test1() 方法中调用了 Interface1 接口的 f1() 方法，Interface1 接口存在实现类 ImplClass1、ImplClass2；

当以上开关为开时，Interface1.f1() 方法调用 ImplClass1.f1()、ImplClass2.f1() 方法的调用关系会继续在 TestMulti.test1() 方法对应文件中生成；

当以上开关为关时，生成文件情况如下

TestMulti.test1() 方法对应文件中调用 Interface1.f1() 方法的信息如下：

```
[1]#  [TestMulti:22]	test.call_graph.implement.Interface1:f1	!ext_data!JUMP_MULTI_IMPL@Interface1@f1@ix-_NHnAUilDstHxNyrtxQ#029
```

生成 Interface1.f1() 方法对应的目录，目录名为“Interface1@f1@ix-_NHnAUilDstHxNyrtxQ#029”

在以上目录中，分别生成 ImplClass1.f1()、ImplClass2.f1() 方法对应的保存调用链的文件，文件名为“ImplClass1@f1@28XJlqE5etyRh1WH_e_DLQ#029.txt”、“ImplClass2@f1@FixDUSOINEA0qji9Np3baA#029.txt”

- 支持指定配置文件路径

支持通过 JVM 参数"input.root.path"指定"_jacg_config"、"_jacg_extensions"、"_jacg_find_keyword"、"_jacg_sql"等配置文件目录所在的路径，参数结尾可不指定目录分隔符"/"或"\"

例如以上配置文件目录均在"C:/test"目录中，则可在 JVM 参数中通过以下方式指定

```
-Dinput.root.path=C:/test
```

- 支持处理没有被其他类调用的类

在以前的版本中，假如某个类的方法没有被其他类调用，则不支持为其生成向上或向下的方法完整调用链；在当前版本中进行了支持

- 方法循环调用 Bug 处理

在以前的版本中，生成向上或向下的方法完整调用链时，假如出现方法循环调用，在方法循环调用之后的方法调用可能不会生成出来；在当前版本进行了处理

- 支持指定指定批量写入数据库时每次插入的数量

支持通过 JVM 参数"db.insert.batch.size"指定批量向数据库写入数据时，每次执行插入操作时的记录数量；可用于查找出现重复的注解信息

- 超长注解属性进行截取

在向数据库注解信息表写入数据时，假如注解属性太长，会进行截止，最多保留 3000 字符，避免写入数据库失败

- 支持在 MySQL 中保留多个版本的表

在创建数据库表的 sql 语句中，将索引名称修改为增加了`app.name`参数（需要重新释放相关文件到项目中）

假如需要在 MySQL 中保留多个版本的数据库表，可在每次执行时使用不同的`app.name`参数，使创建的数据库表名不同，能够保留多个版本的表（以前的版本索引名称使用固定值，在 MySQL 中不能重复创建）

## 1.9. (0.7.8)

- 一些内部优化

对二次开发时进行优化与功能增加

- 支持人工向数据库方法调用表增加数据

只支持增加已经存在的类之间的方法调用

需要先禁止数据源自动关闭

- 根据关键字生成到起始方法的调用链优化

根据关键字生成到起始方法的调用链，减少生成文件耗时

- 注解属性处理优化

对类、方法上的注解属性进行处理时，支持全部类型的注解属性，包括数组、注解嵌套等使用方式

- 删除一些类

删除以下不需要使用的类

TestGenSingleCallGraph4ee

TestGenSingleCallGraph4er

GenSingleCallGraph

- 支持提取向上调用链的入口方法信息

支持获取指定方法的向上的调用链，并获取每个调用的对应的入口方法信息

- 修改目录开头的字符

由于字符“\~”在 Excel 中会被显示为-，因此将目录开头的，以及其他配置文件中的字符从“\~”修改为“_”

## 1.10. (0.7.9)

- 一些内部优化

注解处理类、数据库操作类增加方法

## 1.11. (0.8.0)

- 支持每次执行任务使用独立的配置信息

支持通过 Java 代码调用时，每次执行任务使用独立的配置信息（ConfigureWrapper 类变成非静态方式使用），可支持多个任务并行执行（适用于在 Web 项目中使用 java-all-call-graph 的场景）

## 1.12. (1.0.1)

### 1.12.1. 支持获取方法调用中使用的参数值、被调用对象类型等

参数信息在数据库表`method_call_info`

假如需要使方法完整调用链文件中显示方法调用的参数信息，可修改配置文件`_jacg_config/config.properties`，指定`caller.show.raw.method.call.info`参数值为 true

在方法完整调用链最后一列（使用"\t"分隔），为方法调用中使用的参数值、被调用对象类型等信息，以`!ext_data!method_call_info@`开头，为 JSON 字符串格式，各个 key 说明如下：

|key|含义|
|---|---|
|obj|被调用对象的信息|
|args|参数的信息|
|t|可能的类型列表|
|v|可能的值列表|
|sf|可能的静态字段列表|
|sfm|可能的静态字段的方法列表|

#### 1.12.1.1. 示例——参数值、类型、静态字段

- 代码

```java
public static void test() {
    logger.info("test\ra");
    System.out.println("test\ra");
    System.out.println("test\nb");
    System.out.println("test\r\nc");
    System.out.println("test\tc");
    testBigDecimal(BigDecimal.ONE);
    ...
}

public static void testBigDecimal(BigDecimal arg) {
    System.out.println(arg);
}
```

- 解析结果

```java
[0]#test.call_graph.argument.TestArgument1:test()
[1]#  [TestArgument1:18]	java.io.PrintStream:println(java.lang.String)	!ext_data!method_call_info@{"obj":{"sf":["java.lang.System:out"]},"args":{"0":{"v":["test\ra"]}}}
[1]#  [TestArgument1:19]	java.io.PrintStream:println(java.lang.String)	!ext_data!method_call_info@{"obj":{"sf":["java.lang.System:out"]},"args":{"0":{"v":["test\nb"]}}}
[1]#  [TestArgument1:20]	java.io.PrintStream:println(java.lang.String)	!ext_data!method_call_info@{"obj":{"sf":["java.lang.System:out"]},"args":{"0":{"v":["test\r\nc"]}}}
[1]#  [TestArgument1:21]	java.io.PrintStream:println(java.lang.String)	!ext_data!method_call_info@{"obj":{"sf":["java.lang.System:out"]},"args":{"0":{"v":["test\tc"]}}}
[1]#  [TestArgument1:22]	test.call_graph.argument.TestArgument1:testBigDecimal(java.math.BigDecimal)	!ext_data!method_call_info@{"args":{"0":{"sf":["java.math.BigDecimal:ONE"]}}}
[2]#    [TestArgument1:37]	java.io.PrintStream:println(java.lang.Object)	!ext_data!method_call_info@{"obj":{"sf":["java.lang.System:out"]},"args":{"0":{"t":["java.math.BigDecimal"]}}}
```

#### 1.12.1.2. 示例——所有可能的多种参数值

- 代码

```java
int i = (int) System.currentTimeMillis() % 10;
String s1 = (i == 7 ? "a" : "b");

String s2 = "aa";
int ii = 1;
if (i == 7) {
    s2 = "bb";
}

testString(s1);
testString(s2);
```

- 解析结果

```java
[0]#test.call_graph.argument.TestArgument2:test()
[1]#  [TestArgument2:10]	java.lang.System:currentTimeMillis()
[1]#  [TestArgument2:19]	test.call_graph.argument.TestArgument2:testString(java.lang.String)	!ext_data!method_call_info@{"args":{"0":{"v":["a","b"]}}}
[1]#  [TestArgument2:20]	test.call_graph.argument.TestArgument2:testString(java.lang.String)	!ext_data!method_call_info@{"args":{"0":{"v":["bb","aa"]}}}
```

### 1.12.2. 依赖组件

- 数据源修改

使用的数据源由 c3p0 修改为 druid

- 新增依赖组件

com.github.adrninistrator:mybatis-mysql-table-parser

### 1.12.3. 配置参数

删除配置文件`o_g4caller_entry_method_ignore_prefix.properties`，该文件的作用可以通过其他方式替代，且该文件的存在容易造成误导，因此删除

删除配置文件`_jacg_config/config.properties`中的参数`input.ignore.other.package`
默认支持忽略，相关配置文件为空时不忽略

删除配置文件`_jacg_config/config.properties`中的参数`call.graph.jar.list`，使用新的配置文件`i_jar_dir.properties`

删除 RunnerGenAllGraph4CallerSupportIgnore 相关类，固定支持忽略特定的调用关系

数据库相关配置文件拆分，`config_db.properties`

删除配置文件`_jacg_config/config.properties`中的参数`show.method.annotation`、`gen.combined.output`、`show.caller.line.num`

在配置文件``中增加以下参数

|参数名称|参数作用|
|---|---|
|output.root.path|生成文件的根目录|
|db.insert.batch.size|批量写入数据库时每次插入的数量|
|check.jar.file.updated|检查 jar 包文件是否有更新|
|caller.show.raw.method.call.info|生成向下的方法完整调用链时，是否显示原始方法调用信息|

删除参数 PROPERTY_OUTPUT_ROOT_PATH，改到配置文件中
以上参数的说明需要删除

删除参数`write.config.in.result`

为了使`_jacg_config`目录的配置文件名更容易理解，对相关配置文件进行改名：

|修改前|修改后|
|---|---|
|i_allowed_class_prefix.properties|allowed_class_prefix.properties|
|i_jar_dir.properties|jar_dir.properties|
|o_g4callee_class_name.properties|method_class_4callee.properties|
|o_g4caller_entry_method.properties|method_class_4caller.properties|
|o_g4caller_ignore_class_keyword.properties|ignore_class_keyword.properties|
|o_g4caller_ignore_full_method_prefix.properties|ignore_full_method_prefix.properties|
|o_g4caller_ignore_method_prefix.properties|ignore_method_prefix.properties|

`ignore_class_keyword.properties`、`ignore_full_method_prefix.properties`、`ignore_method_prefix.properties`，这三个配置文件，支持在生成向上/向下的方法完整调用链时忽略指定的类或方法（以前的配置文件只支持生成向下的方法完整调用链时忽略）

假如以依赖 jar 包形式使用 java-all-call-graph，可不再执行 UnzipFile 类释放配置文件到项目中，会使用 jar 包中配置文件的默认参数值，可通过 Java 代码对配置参数进行修改

释放 java-callgraph2 配置文件`_javacg_config/config.properties`

#### 1.12.3.1. 生成当前使用的配置信息到单独的文件

#### 1.12.3.2. 不再对生成的结果文件进行合并

#### 1.12.3.3. 对配置参数进行设置的方法名称修改

为了使方法名称更能体现实际作用，将`ConfigureWrapper`类的以下方法名称进行修改：

|修改前的方法名称|修改后的方法名称|
|---|---|
|addConfig|setConfig|
|addOtherConfigSet|setOtherConfigSet|
|addOtherConfigList|setOtherConfigList|

### 1.12.4. 生成文件修改

不再生成_mapping.txt 文件（删除说明）

### 1.12.5. 数据库表

增加数据库表

长度修改

数据库表加前缀"jacg_"

### 1.12.6. 支持更准确地获取方法调用关系（支持 Spring Bean）

#### 1.12.6.1. 支持处理方法调用被调用对象及参数信息

#### 1.12.6.2. 支持增加方法调用关系

#### 1.12.6.3. 父类与子类方法调用优化

### 1.12.7. 生成向上的方法完整调用链支持忽略条件

### 1.12.8. 输出信息优化

#### 1.12.8.1. 方法循环调用

#### 1.12.8.2. 生成方法完整调用链文件耗时太长的辅助信息

## 1.13. (1.0.14)

配置文件`_jacg_config/config.properties`参数`call.graph.output.detail`增加`0: 最详细 完整类名+方法名+方法参数+返回类型`，可以在生成的方法完整调用链结果文件中显示方法的返回类型

配置文件`_jacg_business_data_type/business_data_type_show_4ee.properties`、`_jacg_business_data_type/business_data_type_show_4er.properties`增加可以使用的参数`method_return_generics_type`，指定以上参数时，在生成向上/向下的方法完整调用链结果文件时，显示方法返回类型中涉及集合的泛型类型

## 1.14. (1.0.15)

支持 Spring Controller 类上只有@Controller 类注解，没有@RequestMapping 类注解情况的情况

## 1.15. (2.0.0)

支持识别通过 dto 的 get/set 方法关联的字段关联关系

## 1.16. (2.0.1)

支持处理类的签名中的泛型信息

## 1.17. (2.0.2)

支持处理类的签名中继承或实现的泛型关系

## 1.18. (2.0.3)

支持将 java-callgraph2 生成的文件的数据保存到 Neo4j 图数据库

支持读取 Neo4j 保存的方法调用数据，生成向下的方法完整调用链

## 1.19. (2.0.4)

增加数据库表记录类之间的引用关系

## 1.20. (2.0.5)

增加说明文档，增加示例

## 1.21. (2.0.6)

支持将代码解析数据写入 Neo4j 时同时写入数据库中

## 1.22. (2.0.7)

同上

## 1.23. (2.0.8)

java-callgraph2 使用 2.0.8 版本

为了使 java-callgraph2 的代码及配置文件与“jacg”更容易区分，对代码及配置文件进行以下名称修改

|内容|修改前的名称|修改后的名称|
|---|---|---|
|包名|com.adrninistrator.javacg|com.adrninistrator.javacg2|
|主类|com.adrninistrator.javacg.stat.JCallGraph|com.adrninistrator.javacg2.entry.JavaCG2Entry|
|目录、文件名称|javacg|javacg2|
|类名前缀|JavaCG|JavaCG2|

`当升级到该版本时，假如之前有对目录进行过分析，则相关目录中的“-javacg_merged.jar”文件需要删除`

## 1.24. (2.0.9)

### 1.24.1. java-callgraph2 组件版本

java-callgraph2 组件升级版本为 2.0.8

### 1.24.2. 增加参数

_jacg_config/config.properties 配置文件增加参数

- drop.or.truncate.table

在插入数据库表前，对表执行 DROP(false) 还是 TRUNCATE(true) 操作

- gen.call.graph.num.limit

生成向上/向下的方法完整调用链时，每个方法允许生成的方法调用数量限制，默认为 0，小于等于 0 代表不限制

### 1.24.3. 增加数据库表

```
jacg_class_ext_impl_generics_type 类的继承或实现的泛型信息
jacg_class_signature_generics_type 类的签名中的泛型信息
jacg_javacg2_config java-callgraph2 组件使用的配置参数信息表
```

### 1.24.4. 删除数据库表

```
jacg_class_sig_ext_impl_generics 类的签名中继承或实现的泛型关系
jacg_class_signature_ei1 类的签名中涉及继承与实现的信息表 1
jacg_class_signature_generics 类的签名中的泛型信息
```

### 1.24.5. 增加字段的数据库表

主要涉及内容：是否数组、泛型相关的数据、Spring Controller 方法是否可能用于文件/上传下载

```
jacg_field_generics_type 非静态字段中涉及的泛型类型
jacg_field_info 字段信息表
jacg_get_method dto 的 get 方法及字段
jacg_method_arg_generics_type 方法参数泛型类型
jacg_method_argument 方法参数类型
jacg_method_info 方法的信息表
jacg_method_return_generics_type 方法返回泛型类型
jacg_set_method dto 的 set 方法及字段
jacg_sf_field_method_call static、final 字段初始化方法信息表
jacg_spring_controller Spring Controller 信息表
```

## 1.25. （2.1.0）

## 1.26. 增加功能

### 1.26.1. 支持查询指定枚举的指定常量名称的指定字段在初始化时的值

com.adrninistrator.jacg.handler.enums.EnumsHandler:queryEnumFieldValue

### 1.26.2. _jacg_config\config.properties 配置文件增加参数

#### 1.26.2.1. call.graph.gen.separate.stack

生成方法完整调用链时，是否需要为每个调用堆栈生成独立的文件，仅当 call.graph.output.detail=1 时支持

#### 1.26.2.2. parse.other.type.file

解析 jar 包时，是否对 .xml、.properties 等其他格式的文件进行解析，false: 不解析，true: 解析

### 1.26.3. 增加数据库表

```
dup_class_info  重复同名类的信息表
dup_method_info 重复同名类的方法的信息表
enum_init_arg_field 枚举类构造函数参数与字段赋值关系表
enum_init_assign_info   枚举类初始化赋值信息表
method_return_const_value   方法返回的常量值（含 null）
method_return_field_info    方法返回的字段（含枚举常量）
```

### 1.26.4. 修改数据库表

|表名|操作|内容|
|---|---|---|
|class_info|增加字段|class_path_in_jar 类在 jar 包中的路径|
|method_call|增加字段|callee_array_dimensions 被调用方，对象数组的维度，为 0 代表不是数组类型|
|method_call|增加字段|description 描述信息，默认为空|
|method_return_arg_seq|修改字段名|caller_method_hash 修改为 method_hash|
|method_return_arg_seq|修改字段名|caller_full_method 修改为 full_method|
|method_return_call_id|修改字段名|caller_method_hash 修改为 method_hash|
|method_return_call_id|修改字段名|caller_full_method 修改为 full_method|

### 1.26.5. 单元测试类修改

原有的 test.runbycode 包名中的类名以 TestRBC 开头的单元测试类，修改到 test.runbycodemain 包中

## 1.27. （3.0.0）

主要修改了配置参数指定方式，其他功能差别不大

### 1.27.1. 删除配置文件

- _jacg_config/jar_dir.properties

用于指定需要处理的 jar 包路径，或保存 class、jar 文件的目录路径

删除当前配置文件后，需要使用 java-callgraph2 组件的同名配置文件

- _jacg_config/allowed_class_prefix.properties

用于指定 java-callgraph2 解析类时需要处理的类名或包名前缀，以及 java-all-call-graph 在写入数据库时需要写入的类名或包名前缀

删除当前配置文件后，可以通过 java-callgraph2 组件提供的配置达到相同的控制效果

- _jacg_field_relationship/fr_eq_conversion_method.properties

当前配置文件在处理通过 get/set 方法的字段关联关系时使用，指定方法返回值与被调用对象或参数认为是等值转换的方法，在 java-callgraph2 中使用

删除当前配置文件后，需要使用 java-callgraph2 组件的同名配置文件

### 1.27.2. 增加配置文件

- _jacg_extensions/javacg2_method_call_extensions.properties

用于指定 java-callgraph2 组件在处理方法调用时的扩展类

- _jacg_extensions/jacg_method_call_extensions.properties

用于指定 java-all-call-graph 组件在处理方法调用时的扩展类

### 1.27.3. 删除数据库表

- allowed_class_prefix

允许处理的类名或包名前缀

### 1.27.4. com.adrninistrator.jacg.runner.RunnerWriteDb 类修改

使用当前类的有参数构造函数时，增加参数 1 com.adrninistrator.javacg2.conf.JavaCG2ConfigureWrapper ，需要指定 java-callgraph2 组件使用的配置包装类

修改后的构造函数参数如下：

```java
(JavaCG2ConfigureWrapper javaCG2ConfigureWrapper, ConfigureWrapper configureWrapper)
```

删除包含参数的 run 方法 run(JavaCG2ConfigureWrapper javaCG2ConfigureWrapper)

### 1.27.5. com.adrninistrator.jacg.runner.RunnerWriteCallGraphFile 类修改

同上

### 1.27.6. 支持识别通过反射调用的方法（被调用对象+被调用方法名称）

- 通过反射调用方法的工具类方法

如下所示的 TestReflectionUtil1.runByReflection() 方法用于通过反射执行被调用对象 obj 被调用方法 methodName，被调用参数使用 args

```java
public class TestReflectionUtil1 {
    public static void runByReflection(Object obj, String methodName, Object... args) {
        ...
```

例如以下代码，代表通过反射执行 FRCDtoA 类的 testStrFRCDtoA 方法，使用的参数为"test2DMethodCallReturn"

```java
  TestReflectionUtil1.runByReflection(new FRCDtoA(), "testStrFRCDtoA", "test2DMethodCallReturn");
```

- 支持识别以上方法调用的示例代码

在示例代码 test.runbycode.extensions.methodcall.TestAddMethodCall4Reflection1 中展示了怎样识别以上通过反射调用的方法，并补充对应的调用关系

需要在 java-all-call-graph 组件的配置文件 _jacg_extensions/javacg2_method_call_extensions.properties 中指定扩展类，并在配置文件 _jacg_extensions/jacg_method_call_extensions.properties 中指定扩展类，在调用 com.adrninistrator.jacg.runner.RunnerWriteDb 类解析 jar 文件并写入数据库前指定

参考对应扩展类：test.runbycode.extensions.methodcall.JavaCG2Reflection1MethodCallExtension、test.runbycode.extensions.methodcall.JACGReflection1MethodCallExtension

## 1.28. （3.0.1）

### 1.28.1. 支持识别通过反射调用的方法（被调用对象+被调用方法名称+被调用方法参数类型）

支持区分被调用方法参数类型，示例类同上

## 1.29. (3.0.2)

### 1.29.1. 支持为通过 Apache Commons Chain 调用的方法补充方法调用

- 通过 Apache Commons Chain 调用方法的示例

支持为 org.apache.commons.chain.impl.ChainBase:addCommand(org.apache.commons.chain.Command) 方法补充被调用方法

例如在测试类 test.callgraph.chain.use.TestUseChain1 中，通过以下方式调用了以上方法：

```java
    @Resource(name = TestChainCommandService1.SERVICE_NAME)
    private Command commandService1;

    @Autowired
    @Qualifier(TestChainCommandService2.SERVICE_NAME)
    private Command commandService2;

    @Test
    public void run() throws Exception {
        ChainBase chain = new ChainBase();
        chain.addCommand(new TestChainCommand1());
        chain.addCommand(commandService1);
        chain.addCommand(commandService2);
        Context context = new ContextBase();
        chain.execute(context);
    }
```

- 支持识别以上方法调用的实现方式

增加一条方法调用，调用者方法为 org.apache.commons.chain.impl.ChainBase:addCommand(org.apache.commons.chain.Command) ，被调用者方法为以上方法参数 1 对应的参数类型，即 org.apache.commons.chain.Command 接口的实现类类型

- 支持识别以上方法调用的示例代码

在示例代码 test.runbycode.extensions.methodcall.apachecommonschain.TestAddMethodCall4ApacheCommonsChain 中展示了怎样识别以上通过 Apache Commons Chain 调用的方法，并补充对应的调用关系

需要在 java-all-call-graph 组件的配置文件 _jacg_extensions/javacg2_method_call_extensions.properties 中指定扩展类 com.adrninistrator.jacg.extensions.methodcall.JavaCG2ApacheCommonsChainMethodCallExtension ，并在配置文件 _jacg_extensions/jacg_method_call_extensions.properties 中指定扩展类 com.adrninistrator.jacg.extensions.methodcall.JACGApacheCommonsChainMethodCallExtension ，在调用 com.adrninistrator.jacg.runner.RunnerWriteDb 类解析 jar 文件并写入数据库前指定

- 忽略 org.apache.commons.chain.Command:execute() 方法调用实现类方法的调用

假如在解析 jar 文件时指定了 Apache Commons Chain 的 commons-chain-xx.jar，则需要通过 java-callgraph2 组件的表达式配置文件 _javacg2_parse_method_call_switch/parse_ignore_method_call_er.av 指定忽略 org.apache.commons.chain.Command:execute() 方法调用实现类方法的调用，以避免以上方法调用出现在生成的方法完整调用链中

### 1.29.2. 支持识别方法调用中被调用对象与参数使用的值（支持枚举）

支持识别方法调用中被调用对象与参数使用的值，包括指定常量、枚举常量、枚举常量的方法调用返回值

增加方法 com.adrninistrator.jacg.handler.methodcall.MethodCallInfoHandler:queryMethodCallWithValueSupportEnum(java.lang.String, java.lang.String, int...) 用于实现以上功能

示例代码参考 test.runbycode.handler.methodcallargs.TestMethodCallArgValue

### 1.29.3. 完善 gradle 任务 gen_run_jar

复制 java-callgraph2 组件中的配置文件

复制 test 模块依赖组件的 jar 文件更准确

## 1.30. (3.0.3)

### 1.30.1. 删除配置参数

#### 1.30.1.1. _jacg_config/config.properties

```
# 解析 jar 包时，是否对。xml、.properties 等其他格式的文件进行解析，false: 不解析，true: 解析
parse.other.type.file=true

# 解析 jar 包时，是否处理通过 get/set 方法关联的字段关联关系，false: 不处理，true: 处理
handle.get.set.field.relationship=false
```

java-callgraph2 相关的配置参数改为直接在 java-callgraph2 中指定

### 1.30.2. 增加配置参数

```
# 生成调用链时，是否需要将调用链数据写入文件
call.graph.write.to.file=true

# 生成调用链时，是否需要在内存中返回调用链数据
# 不能与 call.graph.write.to.file 开关同时设置为 false
# _jacg_config/method_class_4caller.properties 或 _jacg_config/method_class_4callee.properties 配置文件中只能一个需要处理的方法
# 设置为 true 时，可通过 gen.call.graph.num.limit 开关设置允许生成的方法调用数量限制
call.graph.return.in.memory=false

# 生成调用链时，文件名是否使用更短的模式，以避免超过 Windows 文件系统支持的长度
# 若是，则文件名仅包含对应方法的 HASH+长度；若否，则文件名还会包含方法的唯一类名及方法名
call.graph.file.short.mode=false
```

### 1.30.3. 增加功能

- 生成调用链时，支持在内存中返回调用链数据

参考以下方法

```
test.runbycodemain.TestRBCRunnerGenAllGraph4Callee#testReturnInMemory
test.runbycodemain.TestRBCRunnerGenAllGraph4Caller#testReturnInMemory
```

配置参数如上

- 生成调用链时，文件名支持使用更短的模式

生成的调用链文件名为 {方法 HASH+长度}.txt

配置参数如上

### 1.30.4. 生成调用链优化

生成方法完整调用链时，假如指定的类或方法不存在，也不会报错

当生成的方法完整调用链为空（向下或向上没有被调用方法或调用方法）时，调用链文件（排除文件后缀）以“!empty”结尾

当指定的类或方法不存在时，调用链文件（排除文件后缀）以“!not_found”结尾

### 1.30.5. 增加数据库表

#### 1.30.5.1. jacg_mybatis_ms_formated_sql

MyBatis XML 中格式化后的 sql 文本（使用 MySQL）

## 1.31. (3.0.4)

修复 bug

```log
ERROR AbstractWriteDbHandler.handle(500) - 出现异常 WriteDbHandler4ClassReference 
com.adrninistrator.javacg2.exceptions.JavaCG2RuntimeException: 当前类依赖的数据库表还未写入 WriteDbHandler4ClassName DTIE_CLASS_REFERENCE
```

## 1.32. (3.0.5)

优化 _jacg_config/config.properties 配置文件参数 call.graph.write.to.file=false，call.graph.return.in.memory=true 时返回的内存中的方法完整调用链不包含方法注解的问题

## 1.33. (3.0.6)

对比 jar 不同版本的方法变动并生成对应向上方法完整调用链，解决 jar 文件未修改时也被认为发生修改的问题

生成测试用 jar 文件时输出目录修改为 build

## 1.34. (3.1.0)

### 1.34.1. 数据库表修改

以下数据库表增加方法返回类型字段

```
class_ext_impl_generics_type
dup_method_info
field_generics_type
field_info
get_method
method_annotation
method_arg_annotation
method_arg_generics_type
method_argument
method_call_method_call_return
method_catch
method_finally
method_info
method_line_number
method_return_arg_seq
method_return_call_id
method_return_const_value
method_return_field_info
method_return_generics_type
method_throw
set_method
sf_field_method_call
spring_controller
spring_task
```

### 1.34.2. 计算方法 HASH 增加返回类型

之前计算方法 HASH 作为方法唯一标识时，使用完整类名+方法名+方法参数类型；从当前版本开始，在以上基础上增加方法返回类型

即使用完整类名+方法名+方法参数类型+方法返回类型计算方法 HASH

### 1.34.3. 配置文件修改

_jacg_config/method_class_4callee.properties、_jacg_config/method_class_4caller.properties 支持指定需要解析的方法的返回类型

### 1.34.4. 比较 jar 包方法变化并生成影响范围功能修改

修改 com.adrninistrator.jacg.diff.runner.RunnerGenJarDiffCalleeGraph:generate 方法返回类型

在返回类型中增加各个 jar 包中发生变化的方法信息

### 1.34.5. 支持 spring-boot jar 形式的组件版本检查

java-all-call-graph 会检查当前使用的特定组件是否为指定的版本，支持 spring-boot jar 形式执行时的检查

## 1.35. (3.2.0)

### 1.35.1. 在代码中指定配置参数时支持使用默认值

在代码中指定配置参数时，若存在参数值未指定，则使用默认值，简化代码

### 1.35.2. 增加数据库表

- method_call_non_static_field

方法调用使用非静态字段信息表

- method_call_static_field_mcr

方法调用使用静态字段方法调用返回值

### 1.35.3. 生成调用链文件增加深度限制配置参数

参数名称    gen.call.graph.depth.limit

参数作用    生成调用链文件时，允许生成的方法完整调用链深度限制，默认为 0，小于等于 0 代表不限制

### 1.35.4. 生成的其他形式的调用堆栈文件修改

#### 1.35.4.1. _jacg_config/config.properties 配置文件参数修改

参数作用    生成方法完整调用链时，是否需要生成其他形式的调用堆栈文件

修改前的参数名称    call.graph.gen.separate.stack

修改后的参数名称    call.graph.gen.stack.other.forms

#### 1.35.4.2. 生成的其他形式的调用堆栈文件修改目录名

原有目录名

_separate

修改后的目录名

_other_forms

#### 1.35.4.3. 生成的其他形式的调用堆栈文件名修改

修改以下文件的文件名，并增加表头

- 文件 1

包含表头的，以 TAB 分隔的调用堆栈文件，对应生成向上的方法完整调用链

原有文件名	_stack_callee.md

修改后的文件名	callee_stack_table.md

- 文件 2

包含表头的，以 TAB 分隔的调用堆栈文件，对应生成向下的方法完整调用链

原有文件名	_stack_caller.md

修改后的文件名	caller_stack_table.md

- 文件 3

方法的调用堆栈信息汇总，对应生成向上的方法完整调用链

原有文件名	_summary_callee.md

修改后的文件名	callee_stack_summary.md

- 文件 4

方法的调用堆栈信息汇总，对应生成向下的方法完整调用链

原有文件名	_summary_caller.md

修改后的文件名	caller_stack_summary.md

### 1.35.5. 增加解析 jar 文件时获取的自定义数据表

表名为 parsed_custom_data，用于保存解析 jar 文件时获取的自定义数据

表中包含数据的类型、key、值字段

### 1.35.6. JarDiff 功能修改

#### 1.35.6.1. 包名修改

修改前 com.adrninistrator.jacg.diff

修改后 com.adrninistrator.jacg.jardiff

#### 1.35.6.2. JarDiff 功能配置文件修改

修改前  _jacg_jar_diff_callee_graph/jar_diff_dir.properties

修改后  _jacg_jar_diff/jar_diff_callee_graph_dir.properties

#### 1.35.6.3. JarDiff 功能生成的文件目录修改

修改前  _stack/_separate

修改后  {当前生成调用链文件根目录}/_callee_jar_diff_summary

#### 1.35.6.4. JarDiff 功能生成的文件名称修改

- 文件 1

通过比较 jar 文件找到的有修改的方法基本信息

原有文件名  _modified_methods_base.md

修改后的文件名  modified_methods_base.md

- 文件 2

通过比较 jar 文件找到的有修改的方法到入口方法的堆栈信息

原有文件名  _modified_methods_stack.md

修改后的文件名  modified_methods_stack.md

#### 1.35.6.5. JarDiff 功能返回类型修改

对应方法为 com.adrninistrator.jacg.diff.runner.RunnerGenJarDiffCallGraph:generate

修改前返回类型  bool

修改后返回类型  com.adrninistrator.jacg.diff.dto.result.JarDiffResult

JarDiffResult 类中包含了每个发生变化的 jar 文件中发生变化的方法信息

#### 1.35.6.6. JarDiff 功能支持生成向下的方法完整调用链

对应类为 com.adrninistrator.jacg.diff.runner.RunnerGenJarDiffCallerGraph

增加的配置文件为 _jacg_jar_diff/jar_diff_caller_graph_dir.properties

详细说明见 [比较 jar 文件修改的方法的调用链及影响范围](usage_scenarios/jar_diff_call_graph.md)

#### 1.35.6.7. JarDiff 功能支持使用解析 jar 文件时获取的自定义数据填充入口方法信息

- 解析 jar 文件并写入数据库阶段处理

在创建 com.adrninistrator.jacg.diff.runner.RunnerGenJarDiffCalleeGraph 对象之前，需要进行以下处理，以在解析 jar 文件并写入数据库阶段处理能够将自定义数据写入新增的 parsed_custom_data 表中

在配置文件 _jacg_extensions/code_parser.properties 中指定解析 jar 文件时获取自定义数据的类

该类需要为 com.adrninistrator.jacg.extensions.codeparser.jarentryotherfile.AbstractCodeParserWithCustomData 类的子类，在 chooseJarEntryOtherFileExt 方法中指定需要处理的 jar 文件中的文件后缀，在 parseJarEntryOtherFile 方法中对 jar 文件中的文件输入流进行处理，调用 writeData2File 方法可将数据写入 parsed_custom_data 文件中，后续会写入新增的 parsed_custom_data 表中

通过 Java 代码设置配置参数时，可通过下以方式指定解析 jar 文件时获取自定义数据的类

```java
   configureWrapper.addOtherConfigList(OtherConfigFileUseListEnum.OCFULE_EXTENSIONS_CODE_PARSER, xxx.class.getName());
```

- JarDiff 并生成向上的方法完整调用链及调用堆栈阶段处理

在创建 com.adrninistrator.jacg.diff.runner.RunnerGenJarDiffCalleeGraph 对象时，需要在构造函数中传入 com.adrninistrator.jacg.handler.entrymethodinfo.AbstractEntryMethodInfoFiller 数组，即对入口方法信息填充的类

在入口方法信息填充的类的 query 方法中，可调用 com.adrninistrator.jacg.handler.businessdata.ParsedCustomDataHandler 类从新增的 parsed_custom_data 表查询数据

按照需要实现 com.adrninistrator.jacg.dto.entrymethodinfo.BaseEntryMethodInfo 的子类，并在以上 query 方法中返回

- 示例代码

test.runbycode.jardiffcallgraph.TestRunnerGenJarDiffCallGraphOneJarDiff#testJarDiffCalleeGraphPCD

执行完毕后，在生成的 _jacg_o_ee/{子目录}/_callee_jar_diff_summary/modified_methods_stack.md 文件的“入口方法信息”列会包含自定义数据，如以下 type=xml_command 的数据

```
入口方法	入口方法信息
test.diffjar.controller.TestController1:get1()	{"type":"spc","controllerUri":"/test1/get1"}
test.diffjar.controller.TestController1:get2()	{"type":"spc","controllerUri":"/test1/get2"}
test.diffjar.controller.TestController1:post(java.lang.String)	{"type":"spc","controllerUri":"/test1/post"}
test.diffjar.controller.TestController1:get1()	{"type":"spc","controllerUri":"/test1/get1"}
test.diffjar.service.TestService1:commandA2()	
test.diffjar.service.TestService1:commandA()	{"type":"xml_command","commandKey":"command_a"}
test.diffjar.service.TestService1:commandB()	{"type":"xml_command","commandKey":"command_b"}
test.diffjar.controller.TestController1:get1()	{"type":"spc","controllerUri":"/test1/get1"}
test.diffjar.task.TestTask1:test1()	{"type":"spt"}
test.diffjar.controller.TestController1:post(java.lang.String)	{"type":"spc","controllerUri":"/test1/post"}
test.diffjar.task.TestTask1:test1()	{"type":"spt"}
test.diffjar.task.TestTask1:test2()	{"type":"spt"}
```

#### 1.35.6.8. JarDiff 功能支持比较 MyBatis XML 的 SQL 语句变化（使用 MySQL）

- JarDiff 并生成向上的方法完整调用链及调用堆栈时支持以上变化

对于使用 MySQL 的 MyBatis 的 XML 中的 SQL 语句，若发生变化，支持生成对应的 Mapper 方法向上的方法完整调用链及调用堆栈

- mybatis_ms_formated_sql 表增加字段

sql_hash

#### 1.35.6.9. JarDiff 功能支持过滤发生变化的方法

- 使用方式

在 JarDiff 功能入口类 com.adrninistrator.jacg.jardiff.runner.RunnerGenJarDiffCalleeGraph、com.adrninistrator.jacg.jardiff.runner.RunnerGenJarDiffCallerGraph 的构造函数最后增加了变长参数 ModifiedMethodFilterInterface... modifiedMethodFilters ，用于指定 JarDiff 功能对找到的发生变化的方法的过滤器

以上参数可为空，若为空则不对发生变化的方法进行过滤

若需要在 JarDiff 功能过滤发生变化的方法，需要实现 com.adrninistrator.jacg.jardiff.filter.ModifiedMethodFilterInterface 接口，并在以上构造函数中传入

- 示例代码

test.runbycode.jardiffcallgraph.TestRunnerGenJarDiffCallGraphOneJarDiff#testJarDiffCalleeGraphFilter

test.runbycode.jardiffcallgraph.TestRunnerGenJarDiffCallGraphOneJarDiff#testJarDiffCallerGraphFilter

### 1.35.7. 调用 java-callgraph2 组件失败时支持不结束流程

假如 java-callgraph2 组件的配置文件_javacg2_config/config.properties 参数 continue.when.error=true，则调用 java-callgraph2 组件解析 jar 文件失败时不结束流程

### 1.35.8. 修改 jar 文件未修改时是否跳过写数据库参数

#### 1.35.8.1. 删除配置方法

删除 com.adrninistrator.jacg.runner.RunnerWriteDb:setSkipWhenNotModified() 方法

#### 1.35.8.2. 增加配置参数

在配置文件_jacg_config/config.properties 增加参数 skip.write.db.when.jar.not.modified

需要解析的 jar 文件没有变化时是否跳过写数据库操作，true：跳过，false：不跳过

### 1.35.9. 查找指定方法的参数使用的常量值（支持枚举）功能调整

查找指定方法的参数使用的常量值（支持枚举）的功能，从 com.adrninistrator.jacg.handler.methodcall.MethodCallInfoHandler 类的 queryMethodCallArgValuesSupportEnum 、 queryMethodCallWithValueByClassMethodSupportEnum 、 queryMethodCallWithValueByMethodSupportEnum 方法，移动到单独的类 com.adrninistrator.jacg.handler.methodcall.FindMethodCallInfoHandler

### 1.35.10. 增加查找指定数据在方法调用中使用情况的功能

#### 1.35.10.1. 查找指定常量值在方法调用中的使用情况

- 查找在方法调用中有被使用的指定常量值

com.adrninistrator.jacg.handler.methodcall.MethodCallInfoHandler:queryConstValueMCIByType

- 查找指定常量值在方法调用中的使用情况

com.adrninistrator.jacg.handler.methodcall.FindMethodCallByCallInfoHandler:queryMethodCallByConstantValue(com.adrninistrator.javacg2.common.enums.JavaCG2ConstantTypeEnum, java.lang.String)

- 查找指定常量值在指定方法被调用时的使用情况

com.adrninistrator.jacg.handler.methodcall.FindMethodCallByCallInfoHandler:queryMethodCallByConstantValue4Method(com.adrninistrator.javacg2.common.enums.JavaCG2ConstantTypeEnum, java.lang.String, java.lang.String, java.lang.String)

com.adrninistrator.jacg.handler.methodcall.FindMethodCallByCallInfoHandler:queryMethodCallByConstantValue4Method(com.adrninistrator.javacg2.common.enums.JavaCG2ConstantTypeEnum, java.lang.String, java.lang.String)

#### 1.35.10.2. 查找指定字段（含枚举常量）在方法调用中的使用情况

- 查找在方法调用中有被使用的指定类的字段（含枚举常量）

com.adrninistrator.jacg.handler.methodcall.MethodCallClassFieldHandler:queryMethodCallClassField4Class

com.adrninistrator.jacg.handler.methodcall.MethodCallClassFieldHandler:queryMethodCallClassField4ClassField

- 查找指定字段（含枚举常量）在方法调用中的使用情况

com.adrninistrator.jacg.handler.methodcall.FindMethodCallByCallInfoHandler:queryMethodCallByClassField

- 查找指定字段（含枚举常量）在指定方法被调用时的使用情况

com.adrninistrator.jacg.handler.methodcall.FindMethodCallByCallInfoHandler:queryMethodCallByClassField4Method(boolean, java.lang.String, java.lang.String, java.lang.String, java.lang.String)

com.adrninistrator.jacg.handler.methodcall.FindMethodCallByCallInfoHandler:queryMethodCallByClassField4Method(boolean, java.lang.String, java.lang.String, java.lang.String)

- 修改方法调用使用静态字段信息处理类名及方法名

修改前

com.adrninistrator.jacg.handler.methodcall.MethodCallStaticFieldHandler:queryClassStaticFieldNameList

修改后

com.adrninistrator.jacg.handler.methodcall.MethodCallClassFieldHandler:queryClassFieldNameInMCList

- 删除用于生成方法调用使用静态字段信息报告文件的类

com.adrninistrator.jacg.handler.methodcall.reporter.MethodCallStaticFieldReporter

#### 1.35.10.3. 查找指定字段（含枚举常量）的方法调用返回值在方法调用中的使用情况

- 查找在方法调用中有被使用的指定类的字段（含枚举常量）的方法调用返回值

com.adrninistrator.jacg.handler.methodcall.MethodCallClassFieldHandler:queryMethodCallStaticFieldMCR4Class

com.adrninistrator.jacg.handler.methodcall.MethodCallClassFieldHandler:queryMethodCallStaticFieldMCR4ClassField

- 查找指定字段（含枚举常量）的方法调用返回值在方法调用中的使用情况

com.adrninistrator.jacg.handler.methodcall.FindMethodCallByCallInfoHandler:queryMethodCallByStaticFieldMCR

- 查找指定字段（含枚举常量）的方法调用返回值在指定方法被调用时的使用情况

com.adrninistrator.jacg.handler.methodcall.FindMethodCallByCallInfoHandler:queryMethodCallByStaticFieldMCR4Method(java.lang.String, java.lang.String, java.lang.String, java.lang.String)

com.adrninistrator.jacg.handler.methodcall.FindMethodCallByCallInfoHandler:queryMethodCallByStaticFieldMCR4Method(java.lang.String, java.lang.String, java.lang.String)

### 1.35.11. 增加检查 LoggerFactory.getLogger 方法参数是否都是当前类的功能

test.runbycode.analysejacg.TestAnalyseJACG3CheckLoggerClass

### 1.35.12. 优化配置参数提示方式

当配置参数使用有误时，同时提示在配置文件及代码中进行配置的方式

### 1.35.13. 自定义业务功能数据示例

自定义业务功能数据写入及生成调用链时进行展示示例设置为可见 

java-all-call-graph\src\test\java\test\runbycode\businessdata

### 1.35.14. 增加查询 Spring Bean 的方法

com.adrninistrator.jacg.handler.spring.SpringHandler#querySpringBeanByClassName

com.adrninistrator.jacg.handler.spring.SpringHandler#querySpringBeanByBeanName

#### 1.35.14.1. 数据库表修改

spring_bean 表增加字段 simple_class_name

### 1.35.15. 在内存中返回方法完整调用链时，支持返回多个方法的结果

com.adrninistrator.jacg.runner.RunnerGenAllGraph4Callee:getAllMethodCallLineData4EeMap 方法返回类型修改为 `Map<String, List<MethodCallLineData4Ee>>`

com.adrninistrator.jacg.runner.RunnerGenAllGraph4Caller#getAllMethodCallLineData4ErMap 方法返回类型修改为 `Map<String, List<MethodCallLineData4Er>>`

## 1.36. (3.2.1)

java-callgraph2 组件版本使用 3.2.0

## 1.37. (3.3.0)

### 1.37.1. 修改处理 Spring XML 的类

修改 com.adrninistrator.jacg.extensions.codeparser.jarentryotherfile.SpringTaskXmlCodeParser 类名为 SpringXmlCodeParser

功能由获取 XML 中定义的 Spring 定时任务信息，修改为获取 XML 中定义的 Spring 信息，包括定时任务、AOP 信息，但不获取 Bean 信息

### 1.37.2. jar_info 表增加记录最终解析的 jar 文件路径

类型为 FJ

### 1.37.3. JarDiff 生成的有修改的方法向上到入口方法的信息增加被调用方法信息

在 com.adrninistrator.jacg.jardiff.runner.RunnerGenJarDiffCalleeGraph 类的构造函数增加参数 com.adrninistrator.jacg.handler.calleemethodinfo.AbstractCalleeMethodInfoFiller 数组

假如需要在 JarDiff 生成的有修改的方法向上到入口方法的信息文件中 modified_methods_stack.md 显示被调用方法信息，需要实现 AbstractCalleeMethodInfoFiller 子类，并在调用 RunnerGenJarDiffCalleeGraph 类的构造函数时指定

#### 1.37.3.1. 支持显示被调用方法对应的 MyBatis XML 文件路径（支持 MySQL）

在调用 RunnerGenJarDiffCalleeGraph 类的构造函数时指定 AbstractCalleeMethodInfoFiller 的子类 com.adrninistrator.jacg.handler.calleemethodinfo.CalleeMethodInfoFiller4MyBatisMSXml

输出示例如下

```
被调用完整方法	被调用方法信息
test.diffjar.dao.TestJarDiffTableMapper:selectByPrimaryKey2(java.lang.String)	{"type":"myb_ms_xml","xmlFilePath":"0002@jar-diff-2.0.0.jar/jardiff_mybatis/sqlmap/TestJarDIffTableMapper.xml"}
test.diffjar.dao.TestJarDiffTableMapper:selectByPrimaryKey(java.lang.String)	{"type":"myb_ms_xml","xmlFilePath":"0002@jar-diff-2.0.0.jar/jardiff_mybatis/sqlmap/TestJarDIffTableMapper.xml"}
```

示例代码可参考方法 test.runbycode.jardiffcallgraph.TestAbstractRunnerGenJarDiffCallGraph#doTestJarDiffCalleeGraph

### 1.37.4. JarDiff 功能支持将 MyBatis XML resultMap 变化映射到 Mapper 方法（支持 MySQL）

若某个 MyBatis XML resultMap 发生变化，JarDiff 功能会认为对应的 Mapper 方法也发生了变化，并生成对应的方法完整调用链（支持 MySQL）

#### 1.37.4.1. 数据库表修改

- mybatis_ms_formated_sql

增加字段

```
result_map  XML 的 resultMap 元素值
result_map_hash XML 对应的 resultMap 内容 hash+字节数
```

- mybatis_ms_column

增加字段

```
result_map_id   XML 的 resultMap ID
column_type 数据库字段类型
```

### 1.37.5. 支持生成 Spring AOP 影响的方法

#### 1.37.5.1. 数据库表修改

- spring_bean

增加字段

```
annotation_class_name   在 Java 代码中定义时对应的注解类名
define_class_name_xml_path  在 Java 代码中定义时所在的类名，或在 XML 中定义时对应的文件路径
```

- spring_task

增加字段

```
define_class_name_xml_path  在 Java 代码中定义时所在的类名，或在 XML 中定义时对应的文件路径
```

#### 1.37.5.2. 增加数据库表

- spring_scan_package

Spring 的包扫描路径

- spring_aop_advice

Spring AOP advice 信息

- spring_aop_aspect

Spring AOP aspect 信息

- spring_aop_pointcut

Spring AOP pointcut 信息

- spring_aop_advice_around

Spring AOP advice 的 Around 信息

- spring_aop_advice_affected_method

Spring AOP advice 影响的方法

#### 1.37.5.3. 配置参数写入数据库表修改

- 修改 javacg2_config 数据库表名

修改为 config

保存内容增加 java-all-call-graph 组件解析 jar 文件并写入数据库时使用的配置参数

- 配置参数写入文件

在解析 jar 文件时，将配置参数写入文件 jacg_config

#### 1.37.5.4. 增加配置参数

_jacg_config/config.properties 增加以下配置参数

- parse.spring.aop.info

解析指定的 jar 文件时，是否需要对 Spring AOP 相关信息进行解析

- call.graph.support.spring.aop

生成方法完整调用链文件时，是否需要支持将 Spring AOP 相关的 advice 中的方法调用生成到方法完整调用链文件中

#### 1.37.5.5. 增加配置文件

- _jacg_config/parse_spring_aop_ignore_class_prefix.properties

解析 Spring AOP advice 影响的方法时需要忽略的 Spring Bean 类名配置

#### 1.37.5.6. 对 Spring AOP 支持的处理方式的限制

- 包扫描路径

包扫描路径中可以指定需要处理及忽略的包，暂不处理

- org.springframework.context.annotation.Conditional 注解

Conditional 注解可以指定 Spring Bean 有条件地创建，暂不处理

- Spring AOP 不同方式支持的切面处理范围

​Spring AOP 支持不同的实现方式，如​JDK 动态代理​、CGLIB、AspectJ 等，支持的切面处理范围不相同

只支持静态切点，不支持动态切点（运行时才能够判断）

目前只处理 public、非构造函数、非 static、非 final、非 abstract 方法的切面处理，不区分类是否有接口

- 自调用

不区分是否自调用

- Around 通知中 ProceedingJoinPoint:proceed() 方法调用次数

对于 Around 通知，只支持对 org.aspectj.lang.ProceedingJoinPoint:proceed() 方法调用一次，否则生成支持 Spring AOP 的方法完整调用链时，无法正确处理原有方法的调用

- jar 文件需要添加到配置参数中

需要解析的 Spring Bean 相关类的 jar 文件需要添加到需要解析的 jar 文件配置参数中

在判断 Spring AOP advice 是否会影响某方法时，需要加载对应的类，因此需要将对应的 jar 文件添加到需要解析的 jar 文件配置参数中

#### 1.37.5.7. 使用说明

- 开启 Spring AOP 开关

修改配置文件_jacg_config/config.properties，将 parse.spring.aop.info 参数设置为 true

- 指定解析项目运行时的所有 jar 文件

修改配置文件_javacg2_config/jar_dir.properties，在其中指定解析项目运行时的所有 jar 文件，可使用 jar 文件所在目录，避免在解析 Spring AOP advice 影响方法范围时需要解析的类有缺失

对于 Web 项目，有可能需要指定 Tomcat 等 Web 服务器根目录的 jar 文件目录，避免项目中使用的相关类找不到，如以下错误

```log
java.lang.NoClassDefFoundError: javax/servlet/http/HttpSession
```

- 指定仅解析项目本身的代码

修改配置文件_javacg2_parse_class_method_switch/parse_ignore_class.av，指定仅解析项目本身代码编译的类，以减少需要解析的范围

以上配置文件支持使用 Aviator 表达式，可通过类名或包名等配置需要忽略对哪些类的解析

可指定当包名不是项目本身代码时忽略对应类的解析

```java
!string.startsWith(package_name, 'a.b.c')

!string.startsWithAny(package_name, 'a.b.c.d1', 'a.b.c.d2')
```

## 1.38. (3.3.2)

### 1.38.1. JarDiff 功能增加配置参数

- _jacg_jar_diff/jar_diff_callee_method_prefix.properties

```
# （作用） JarDIff 比较新旧两个目录的 jar 文件，获得发生变化的方法的影响范围（生成向上的方法完整调用链及调用堆栈）使用的配置文件（每行指定一项配置，可指定多行）
# （内容） 指定发生变化的方法中，需要进行处理的方法前缀（若未指定则不限制）
# （格式） 可指定包名，或包名+类名，或包名+类名+方法名，或包名+类名+方法名+参数
# （示例）
# com.test
# com.test.Test1
# com.test.Test1:func1
# com.test.Test1:func1(
# com.test.Test1:func1(java.lang.String)
```

示例见 test.runbycode.jardiffcallgraph.TestRunnerGenJarDiffCallGraphDiffSame:testJarDiffCalleeGraphChooseMethod 方法

- _jacg_jar_diff/jar_diff_caller_method_prefix.properties

```
# （作用） JarDIff 比较新旧两个目录的 jar 文件，获得发生变化的方法向下的方法完整调用链使用的配置文件（每行指定一项配置，可指定多行）
# （内容） 指定发生变化的方法中，需要进行处理的方法前缀（若未指定则不限制）
# （格式） 可指定包名，或包名+类名，或包名+类名+方法名，或包名+类名+方法名+参数
# （示例）
# com.test
# com.test.Test1
# com.test.Test1:func1
# com.test.Test1:func1(
# com.test.Test1:func1(java.lang.String)
```

示例见 test.runbycode.jardiffcallgraph.TestRunnerGenJarDiffCallGraphDiffSame:testJarDiffCallerGraphChooseMethod 方法

## 1.39. (4.0.0)

### 1.39.1. 数据库连接优化

初始化时测试数据库连接，防止数据库无法连接（如数据库密码等信息错误）时死循环尝试连接

### 1.39.2. 配置文件移动目录

以下配置文件从 _jacg_config 目录移动到 _jacg_gen_all_call_graph 目录

```
method_class_4callee.properties
method_class_4caller.properties
```

### 1.39.3. _jacg_config/config.properties 配置文件增加参数

```
# 表达式执行时是否开启调试模式，若开启会在应用日志中输出表达式执行时的详细信息
el.debug.mode=false
```

### 1.39.4. _jacg_config/config_db.properties 配置参数修改

- db.h2.file.path

当前参数在指定 H2 数据库文件路径时，支持指定后缀“.mv.db”，也支持不指定

### 1.39.5. 数据库表修改

- class_reference 表增加字段

jar_num	类所在的 jar 文件序号

- field_info 表增加字段

```
field_type	字段类型（包含数组标志）
jar_num		字段所在的 jar 文件序号
```

- spring_bean 表增加字段

profile	Spring Bean 的 profile

- config 表修改字段类型

config_value 字段类型由 VARCHAR(255) 修改为 TEXT

- 增加数据库表 dup_class_reference

重复同名类的引用关系表

- 增加数据库表 dup_field_info

重复同名类的字段信息表

- 增加数据库表 field_usage_other

使用其他类中字段的使用情况表

- 增加数据库表 method_call_raw_callee

方法调用被调用对象的原始类型表

- 增加数据库表 package_info

包名信息表

- 删除数据库表 javacg2_config

替代为数据库表 config

### 1.39.6. 增加慢查询日志配置

 _jacg_config/config_db.properties 配置文件增加以下参数

- slow.query.switch

数据库慢查询监控开关，若开启，会在应用日志中打印慢查询相关信息，可搜索“出现慢查询”

- slow.query.time

数据库慢查询监控，时间阈值，单位为毫秒，查询耗时大于该值时记录慢查询日志

- slow.query.row.num

数据库慢查询监控，查询结果数量阈值，查询结果数量大于该值时记录慢查询日志

### 1.39.7. JarDiff 功能修改

#### 1.39.7.1. AbstractRunnerGenJarDiffCallGraph 类修改为继承 AbstractRunner

com.adrninistrator.jacg.jardiff.runner.AbstractRunnerGenJarDiffCallGraph 类修改为继承 com.adrninistrator.jacg.runner.base.AbstractRunner

入口修改由 generate() 变成 run()

获取执行结果需要调用 getJarModifiedMethodInfoMap() 方法

### 1.39.8. 输出的文本文件支持生成 Excel 格式的对应文件

JarDiff 等功能生成的以“\t”作为固定分隔符的文本文件，支持生成对应的 Excel 文件，根据每列的文本内容调整列的宽度

_jacg_config/config.properties 配置文件增加对应参数

text.to.excel.width.px  将生成的文本文件转换为 Excel 文件时的宽度像素

### 1.39.9. 配置参数写入数据库 config 表

java-all-call-graph 在解析 jar 文件时，将 java-all-call-graph 组件使用的配置参数写入数据库 config 表

### 1.39.10. 用于过滤的配置参数替换为表达式

#### 1.39.10.1. 生成方法完整调用链过滤相关的配置文件

- 删除的配置文件

```
_jacg_config/ignore_call_type.properties
_jacg_config/ignore_class_keyword.properties
_jacg_config/ignore_full_method_prefix.properties
_jacg_config/ignore_method_prefix.properties
_jacg_config/ignore_method_type_4caller.properties
_jacg_config/include_full_method_prefix.properties
```

- 增加的表达式配置文件

```
_jacg_gen_all_call_graph/gen_call_graph_ignore_method_call.av
```

#### 1.39.10.2. Spring AOP 过滤相关的配置文件

- 删除的配置文件

```
_jacg_config/parse_spring_aop_ignore_class_prefix.properties
```

- 增加的表达式配置文件

```
_jacg_spring_aop/spring_aop_ignore_spring_bean_class.av
```

#### 1.39.10.3. JarDiff 过滤相关的配置文件

- 删除的配置文件

```
_jacg_jar_diff/jar_diff_callee_method_prefix.properties
_jacg_jar_diff/jar_diff_caller_method_prefix.properties
```

- 增加的表达式配置文件

```
_jacg_jar_diff/jar_diff_gen_all_call_graph_ignore_callee.av
_jacg_jar_diff/jar_diff_gen_all_call_graph_ignore_caller.av
```

### 1.39.11. 增加 Java JDK 及依赖库兼容问题扫描功能

见 [Java JDK 及依赖库兼容问题扫描工具](usage_scenarios/jar_compatibility_check.md)

### 1.39.12. 增加解析字符串拼接功能

见 [解析字符串拼接](usage_scenarios/parse_string_append.md)

### 1.39.13. 支持输出方法调用参数类型或值到文件

支持获得指定的方法被调用时，指定的参数所使用的类型或常量值，并写入到文本文件，支持生成 Excel 文件

可继承 com.adrninistrator.jacg.handler.methodcallargs.BaseMethodCallArgInfoRecordHandler 类

参考 test.runbycode.handler.methodcallargs.handler.TestReflectionUtil1MethodCallArgInfoRecordHandler 类

可执行 test.runbycode.handler.methodcallargs.TestMethodCallArgInfoRecordHandler 类上进行验证

### 1.39.14. 支持生成向下方法完整调用链时，方法参数作为被调用对象涉及多态时的类型替换

- 增加配置文件

_jacg_gen_all_call_graph/caller_graph_callee_arg_type_polymorphism.properties

- 背景

在日常开发中，有时可能将某个公共方法的参数类型使用父类/接口的类型，在调用当前公共方法时，传入子类/实现类类型

在这种情况下生成向下的方法完整调用链，需要专门进行处理，才能使方法调用中识别到的被调用类型，使用传入的子类/实现类的类型，而不是方法参数定义的父类/接口的类型

- 示例代码

```java
// 接口
public interface CalleeArgTypePolymorphismInterface1 {
    void cmd1();

    void cmd2();
}

// 实现类
@Service(value = CalleeArgTypePolymorphismChild1A.NAME)
public class CalleeArgTypePolymorphismChild1A extends CalleeArgTypePolymorphismAbstract1 {
    public static final String NAME = "calleeArgTypePolymorphismChild1A";

    @Override
    public void cmd1() {
        System.setProperty("", "");
    }

    @Override
    public void cmd2() {
        System.setIn(null);
    }
}

// 方法参数使用以上接口作为被调用对象
public class CalleeArgTypePolymorphismTool1 {
    public void run1(String str1, CalleeArgTypePolymorphismInterface1 arg1, String str2) {
        System.out.println(str1);

        arg1.cmd1();

        System.getProperty(str2);

        arg1.cmd2();

        System.currentTimeMillis();
    }
}

// 调用以上方法
@Service
public class CalleeArgTypePolymorphismService1 {

    @Resource(name = CalleeArgTypePolymorphismChild1A.NAME)
    private CalleeArgTypePolymorphismInterface1 calleeArgTypePolymorphismInterface1;

    public void testRun1Use1A() {
        CalleeArgTypePolymorphismTool1 calleeArgTypePolymorphismTool1 = new CalleeArgTypePolymorphismTool1();
        calleeArgTypePolymorphismTool1.run1("1", calleeArgTypePolymorphismInterface1, "2");
        System.out.println("test1");
    }
}
```

- 生成的方法完整调用链示例-不进行专门处理

以下为 CalleeArgTypePolymorphismService1:testRun1Use1A() 方法向下的方法完整调用链，仅显示方法调用层级为 1~3 的 CalleeArgTypePolymorphismTool1:run1 方法相关调用链

没有进行专门处理，解析到的 CalleeArgTypePolymorphismTool1:run1 方法中调用的 arg1.cmd1(); 、 arg1.cmd2(); 被调用对象类型都是接口 CalleeArgTypePolymorphismInterface1 ，之后关联到了该接口所有实现类的对应方法

```log
[1]#  [CalleeArgTypePolymorphismService1:25]	test.callgraph.calleeargtypepolymorphism.CalleeArgTypePolymorphismTool1:run1(java.lang.String,test.callgraph.calleeargtypepolymorphism.superchild.CalleeArgTypePolymorphismInterface1,java.lang.String)
[2]#    [CalleeArgTypePolymorphismTool1:21]	test.callgraph.calleeargtypepolymorphism.superchild.CalleeArgTypePolymorphismInterface1:cmd1()
[3]#      [CalleeArgTypePolymorphismInterface1:0]	test.callgraph.calleeargtypepolymorphism.superchild.CalleeArgTypePolymorphismAbstract1:cmd1()
[3]#      [CalleeArgTypePolymorphismInterface1:0]	test.callgraph.calleeargtypepolymorphism.superchild.CalleeArgTypePolymorphismChild1B:cmd1()
[2]#    [CalleeArgTypePolymorphismTool1:23]	java.lang.System:getProperty(java.lang.String)	!no_callee!
[2]#    [CalleeArgTypePolymorphismTool1:25]	test.callgraph.calleeargtypepolymorphism.superchild.CalleeArgTypePolymorphismInterface1:cmd2()
[3]#      [CalleeArgTypePolymorphismInterface1:0]	test.callgraph.calleeargtypepolymorphism.superchild.CalleeArgTypePolymorphismAbstract1:cmd2()
[3]#      [CalleeArgTypePolymorphismInterface1:0]	test.callgraph.calleeargtypepolymorphism.superchild.CalleeArgTypePolymorphismChild1B:cmd2()
```

- 生成的方法完整调用链示例-进行专门处理

以下为 CalleeArgTypePolymorphismService1:testRun1Use1A() 方法向下的方法完整调用链，仅显示方法调用层级为 1~3 的 CalleeArgTypePolymorphismTool1:run1 方法相关调用链

对 CalleeArgTypePolymorphismTool1:run1 方法进行了专门处理，解析到的 CalleeArgTypePolymorphismTool1:run1 方法中调用的 arg1.cmd1(); 、 arg1.cmd2(); 被调用对象类型是实现类 CalleeArgTypePolymorphismChild1A

```log
[1]#  [CalleeArgTypePolymorphismService1:25]	test.callgraph.calleeargtypepolymorphism.CalleeArgTypePolymorphismTool1:run1(java.lang.String,test.callgraph.calleeargtypepolymorphism.superchild.CalleeArgTypePolymorphismInterface1,java.lang.String)
[2]#    [CalleeArgTypePolymorphismTool1:21]	test.callgraph.calleeargtypepolymorphism.superchild.CalleeArgTypePolymorphismChild1A:cmd1()
[3]#      [CalleeArgTypePolymorphismChild1A:17]	java.lang.System:setProperty(java.lang.String,java.lang.String)	!no_callee!
[2]#    [CalleeArgTypePolymorphismTool1:23]	java.lang.System:getProperty(java.lang.String)	!no_callee!
[2]#    [CalleeArgTypePolymorphismTool1:25]	test.callgraph.calleeargtypepolymorphism.superchild.CalleeArgTypePolymorphismChild1A:cmd2()
[3]#      [CalleeArgTypePolymorphismChild1A:22]	java.lang.System:setIn(java.io.InputStream)	!no_callee!
```

- 使用方式

在调用 RunnerGenAllGraph4Caller 类生成向下的完整方法调用前，在配置文件 _jacg_gen_all_call_graph/caller_graph_callee_arg_type_polymorphism.properties 中指定哪些方法参数作为被调用对象涉及多态时的类型替换，或者在代码中使用对应的枚举设置参数

- 示例执行方式

参考以下方法

```
test.runbycode.callgraph.calleeargtypepolymorphism.TestGenCallerGraphCalleeArgTypePolymorphism:testRun1Use1A
test.runbycode.callgraph.calleeargtypepolymorphism.TestGenCallerGraphCalleeArgTypePolymorphism:testRun1Use1B
test.runbycode.callgraph.calleeargtypepolymorphism.TestGenCallerGraphCalleeArgTypePolymorphism:testRun2Use1B23
```

## 1.40. (4.0.1)

### 1.40.1. 问题修复

- 类的引用关系表唯一类名修复

在之前的版本中，类的引用关系表 class_reference 的唯一类名在处理同名类时不正确，修复该问题

### 1.40.2. 增加表达式

- _jacg_jar_compatibility/compatibility_check_ignore_class_reference.av

指定 Jar 兼容性检查快速模式时是否跳过记录特定的类引用关系

### 1.40.3. Jar 兼容性检查快速模式，引用类上的@ConditionalOnClass 注解支持查询外部类的

Jar 兼容性检查快速模式（仅检查被使用的类是否存在），假如某个类引用的被引用类找不到，在生成对应记录时，除了显示引用类上的@ConditionalOnClass 注解值外，也显示引用类对应的外部类上的@ConditionalOnClass 注解值

### 1.40.4. 数据库表类名字段统一加长

数据库表类名相关字段统一加长到 300 字符

### 1.40.5. 支持 PostgreSQL 数据库

假如需要使用 PostgreSQL 数据库，需要修改配置参数中指定的数据库驱动类名与 URL

URL 中需要指定使用的 PostgreSQL 数据库的 schame 名称，可能需要禁用 SSL

建表语句会自动转换为 PostgreSQL 数据库支持的形式，不需要人工修改

之前的版本不支持数据库建表语句中的建表与添加索引分开处理，在当前版本开始支持这种情况

## 1.41. (4.0.2)

### 1.41.1. 示例修改

不影响功能

## 1.42. (4.0.3)

### 1.42.1. 修复 Neo4j 相关功能 Bug

在前面的版本中，使用 Neo4j 时，代码执行过程中会出现异常，修复这个问题

### 1.42.2. 生成调用链以 JSON 格式打印 Spring Controller 的注解属性

对应的 AbstractAnnotationFormatter 子类为 com.adrninistrator.jacg.annotation.formatter.SpringMvcRequestMappingJsonFormatter

生成的注解内容为“@注解类名＠{uri}＠{注解属性的 JSON 字符串}”

配置参数设置示例代码：

```java
configureWrapper.setOtherConfigList(OtherConfigFileUseListEnum.OCFULE_EXTENSIONS_METHOD_ANNOTATION_FORMATTER,
        SpringMvcRequestMappingJsonFormatter.class.getName());
```

可参考 test.runbycodemain.TestRBCRunnerGenAllGraph4Caller:testWriteToFileSPCAnnotationJson 方法

生成的调用链内容示例：

```java
[0]#test.callgraph.spring.mvc.TestSpringController1:test2(test.callgraph.field.cycle.TestUseFieldGenericsCycle1)@org.springframework.web.bind.annotation.RequestMapping＠/test1/test2a＠{"method":{"attributeList":["POST"]},"value":{"attributeList":["/test2a","test2b","test2c"]}}
```

由于 RequestMapping 注解的属性有很多是数组格式，因此输出的 JSON 结构中会有 attributeList 属性

## 1.43. (4.0.4)

### 1.43.1. 生成向下的方法完整调用链时支持显示 throw 标志

在生成向下的方法完整调用链时时，假如某个方法调用属于 throw 指令抛出异常时的方法调用，支持显示 throw 标志

## 1.44. (4.0.5)

### 1.44.1. 支持解析 XML 文件

支持将 XML 文件内容解析为通用格式，保存到对应的数据库表 xml_conf

可使用 com.adrninistrator.jacg.handler.conf.XmlConfHandler 类查询 XML 文件内容

## 1.45. (4.0.6)

### 1.45.1. method_annotation 表增加字段

方法所在的 jar 文件序号

### 1.45.2. method_call_info 表增加字段

```
数组值组合序号
数组维度
数组下标
```

### 1.45.3. spring_controller 表增加字段

方法所在的 jar 文件序号

### 1.45.4. 支持解析反射的方法调用（原生使用方式）

见 [Java 静态分析解析反射方法调用](usage_scenarios/parse_reflection_call.md)

## 1.46. (4.0.7)

使用配置文件指定配置参数时，支持通过代码指定配置文件根目录路径

## 1.47. (4.0.8)

com.ibm.mq.allclient-9.0.5.0.jar 的 com/ibm/msg/client/commonservices/trace/controllerMessages.properties 文件格式有问题，会导致解析失败，兼容这种情况

## 1.48. (4.0.9)

### 1.48.1. 生成调用链文件类增加方法

生成调用链文件的类增加方法，用于获取方法及生成的调用链文件路径

### 1.48.2. 增加配置参数限制 EL 表达式忽略数据文件的最大行数

在配置文件 _jacg_config/config.properties 中增加配置参数 el.ignore.data.max.line.num，默认 10 万行

## 1.49. (4.1.0)

### 1.49.1. 表达式配置参数增加默认值

当前项目的表达式配置参数默认值都是空

### 1.49.2. 配置参数赋值优化

当配置参数赋值为非法值时，优化错误提示

### 1.49.3. 配置参数枚举常量名称修改

com.adrninistrator.jacg.conf.enums.OtherConfigFileUseSetEnum 枚举常量名称修改（原有名称不规范）

|修改前名称|修改后名称|
|---|---|
|OCFULE_BUSINESS_DATA_TYPE_SHOW_4EE|OCFUSE_BUSINESS_DATA_TYPE_SHOW_4EE|
|OCFULE_BUSINESS_DATA_TYPE_SHOW_4ER|OCFUSE_BUSINESS_DATA_TYPE_SHOW_4ER|

## 1.50. (4.1.1)

配置参数描述优化

## 1.51. (4.1.2)

### 1.51.1. 配置参数相关

#### 1.51.1.1. app.name 参数优化

_jacg_config\config.properties 配置文件中的 app.name 参数支持为空，且默认值使用空

### 1.51.2. 增加数据库相关功能

增加查询数据库表名、建表语句、根据任意 SQL 语句查询数据功能

### 1.51.3. 增加数据库表

- method_call_field_actual_type

方法调用被调用对象为非静态字段时的实际类型（运行时多态）

- spring_di_field

Spring 依赖注入字段信息
## 1.52. (4.2.0)

### 1.52.1. class_reference 数据库表增加引用位置列

Jar兼容性检查A2引用位置分类（配合 java-callgraph2 4.1.0.1）：

- class_reference / dup_class_reference 表增加 reference_position 列（多个位置以,分隔，取值 supertype/field_type/method_signature/annotation/method_body），_jacg_sql 对应建表语句同步修改
- WriteDbData4ClassReference 增加 referencePosition 字段；WriteDbHandler4ClassReference（及子类处理重复同名类）按4列读取输出文件
- 注意：已存在的数据库表不会被自动加列，需要重新写库（删除旧H2数据库文件后重新执行写库）才能使用引用位置列

### 1.52.2. 兼容性检查结果文件增加引用位置列

RunnerJarCompatibilityCheckFast 的结果文件（人工复核/链空汇总/全量）增加第9列“引用位置”，取自 class_reference 表的 reference_position 列

### 1.52.3. 分层聚合与分析包增加引用位置

- RunnerJarCompatibilityCheckTriage：决策单元聚合引用位置集合；2.结果分层统计与决策单元、5.预降噪与预降级单元汇总的表格增加“引用位置”列；人工确认清单“判定依据”包含引用位置
- 建议定级（预填）增加A2判据（判据来自解析数据而非库知识）：
  - 含超类/接口位置 → A?（链接期引用：类加载即失败必现，修复排序第一）
  - 全部记录为注解引用 → C?（注解引用缺失：JVM加载期静默丢弃，确认注解是否被框架消费，如@PostConstruct）
- CompatAnalysisPackGenerator：2.决策单元_带预取证.md 增加“引用位置”列

### 1.52.4. 修复结果文件读取器的列数校验（A2引用位置列兼容）

CompatResultReader.parse() 原按列数严格等于8校验结果文件行，与"引用位置"第9列冲突（每行被跳过，下游focused方法级深挖合并模式找不到任何决策单元记录）；改为列数下限校验（少于8列跳过，容忍列尾追加）

### 1.52.5. focused可达性判定增加关键注解已知影响短路

FocusedReachabilityAnalyzer.analyze() 入口短路：单元全部记录的缺失类命中关键注解（CompatibilityCriticalAnnotationEnum，如 javax/jakarta 的 @PostConstruct/@PreDestroy/@Resource）时，直接产出"已知影响"结论（注解类缺失=框架无法识别注解=被注解的自动执行方法不会执行），不再做方法级 BFS（注解消费方是框架反射，静态调用图必然零调用方，会被误判为死代码/降级）

同时查询 focused 小库 method_annotation 列出使用该注解的受影响方法（新增 SqlKeyEnum.FRA_QUERY_METHODS_BY_ANNOTATION、ReachabilityVerdict.VERDICT_KNOWN_IMPACT、UsagePointReachability.END_TYPE_KNOWN_IMPACT）

### 1.52.6. 决策单元噪音分类增加注解单元保护规则

RunnerJarCompatibilityCheckTriage.classifyDecisionUnits() 新增优先级最高的规则：全部缺失类为注解引用（引用位置=annotation）且顶层入口类为项目类（入口类归属为应用jar，或入口类名匹配项目包前缀）时，不自动降噪/降级，保留在人工确认清单（入口类归属计算提前到噪音分类前，共用genEntryClassKindMap）

保护场景：项目代码使用缺失注解=框架可能在运行时处理被注解方法，需人工确认而非自动降噪

### 1.52.7. focused可达性判定增加条件装配守护检查

FocusedReachabilityAnalyzer 框架入口终点依据生成时，查询终点方法的@ConditionalOnProperty/@Profile注解，命中时追加"⚠有条件装配守护"提示（不影响可达判定本身，由AI结合项目配置判断是否实际触发）

### 1.52.8. 生成调用链提速

- 批量缓存：生成调用链时对方法调用的查询改为批量取边（一次取100条替代逐条查询），消除约50%的空结果查询
- 叶子方法预判：生成开始一次性加载有调用边的方法HASH集合，遍历时对无出边方法不再发起空结果查询（实测4Caller方向空结果首查询占查询总数85%）
- 方法注解缓存：按方法HASH缓存注解查询结果，消除重复注解查询
- 行字符串构造优化：线程内复用StringBuilder
- javacg2并行解析线程数透传：配置参数 parse.thread.num 大于1时透传至java-callgraph2（完整模式实测大输入-16%）

### 1.52.9. H2数据库写库后异步收缩

- 写库完毕数据库关闭后，后台线程异步执行H2文件收缩（SHUTDOWN COMPACT），磁盘占用实测下降77%~99%
- 新增配置参数 db.h2.compact（默认true，仅对执行过写操作、非只读、文件大于64MB的H2文件库生效）
- 同JVM内数据库被重新打开时自动取消/等待收缩，JVM退出时等待正在执行的收缩完成

### 1.52.10. 输出文件名超长治理

- Windows MAX_PATH限制导致长方法签名文件名创建失败时，自动截断并追加短HASH保证唯一
- 运行时探测当前环境路径长度上限（长路径支持时放宽，传统MAX_PATH 260环境收紧），仅超长时触发

### 1.52.11. 兼容性检查误报规则层

- 办法F：四类编译器产物噪音规则（动态代理类$$/access$与lambda$合成方法/枚举values与valueOf/桥接签名差异），命中降级到b.3结果文件不进入b.2人工复核
- 办法G：catch守护自动标注（仅ClassNotFoundException/NoClassDefFoundError/LinkageError），利用method_catch表try区间数据，在b.1/b.2记录上标注疑似被守护
- 签名变更明细：b.3桥接记录附带同类同名方法签名
- 新增配置参数 compat.noise.rule（默认true）

### 1.52.12. 兼容性检查新增结果文件

- b.3.被调用方法为编译器产物（人工复核/链空汇总/全量）
- c.3.被使用字段为编译期常量疑似

修复既有缺陷：DupClassReferenceCheckHandler 写结果文件时缺少“@ConditionalOnClass注解属性”列（与文件表头列错位），已补齐空列对齐

### 1.52.13. 兼容性检查配置拆分

|增加或修改文件|文件路径|文件作用|
|---|---|---|
|增加|resources/_jacg_config/compat.properties|兼容性检查相关配置参数（ConfigCompatKeyEnum），独立配置文件|
|修改|resources/_jacg_config/config.properties|移除 20 个 compat.* 配置参数|

- 新增枚举 `com.adrninistrator.jacg.conf.enums.ConfigCompatKeyEnum`，原 `ConfigKeyEnum` 中的 20 个 `compat.*` 参数迁出，参数 key 保持不变
- `ConfigureWrapper` 的配置清理/打印、主配置文件名识别、允许的配置类名均加入新枚举；`RunnerWriteCallGraphFile`、`RunnerWriteDb`（Spring AOP 子进程）的配置导出包含 compat 文件
- `JACGConfigBackfill` 新增“文件缺失时按模板创建”，避免旧配置目录缺少 compat.properties 时读取参数报错

### 1.52.14. 无主库方法级检查的堆预检

- 新增 `NoDbHeapEstimator`：按解析产物 method_info.txt 的方法数估算检查索引所需堆（固定 256MB + 1.28KB/方法，乘 1.5 安全系数）
- 供调用方在索引加载前快速失败并提示建议 -Xmx，避免 OOM 后回退完整主库

### 1.52.15. a.3 自动补写且只补重复同名类

- `RunnerWriteDb`：class-only 模式下仅当解析产物存在重复同名类时才补写；无重复类时不补写（此时 a.3 必然为空）
- `WriteDbHandler4MethodInfo` / `WriteDbHandler4FieldInfo` 增加类名过滤，只写重复同名类的 method_info/field_info
- 291 jar 实测：补写 method_info 由 805,457 行降至 639 行，class-only 写库由约 +70s 降至约 +16s

### 1.52.16. 兼容性检查结果严格文件对比

- 新增 `CompatStrictDiffResult` 与 `CompatResultDiff.strictFileDiff(oldDir, newDir[, fileNameFilter])`
- 逐文件字节级比较 .md/.tsv 结果文件（排除 0.分析总览、_jacg_*、xlsx/log），可发现 a.* 存在性、catch 守卫后缀、c.* 顺序等“缺失记录集合”口径看不到的差异

### 1.52.17. 修复重复同名类信息写入时的空指针

- `WriteDbHandler4DupClassInfo.genData()`：正常解析产物中 dup_class_info 的每个重复同名类在 class_info 中都有原始类记录；查询不到说明库中类信息不完整（如上次写库中断后本次因 jar 未变跳过写库），改为记录 ERROR 并抛出明确异常使写库失败，避免生成不完整的重复类/兼容性检查结果

### 1.52.18. 兼容性检查配置参数精简与合并

- 移除 `compat.method.call.analysis`、`compat.method.call.scope`、`compat.method.call.max.jar.num`、`compat.method.call.reach.depth.limit`
- 无主库相关开关合并为 `compat.nodb.mode`（nodb / nodb-no-retain / db），替代 `compat.class.check.nodb`、`compat.method.check.nodb`、`compat.nodb.retain.parse`
- `compat.class.trace.depth.limit` 更名为 `compat.trace.depth.limit`
- 新增 `compat.focused.db.keep.num`（默认 3），控制 focused 方法级小库的保留数量
- 最新参数清单以 `_jacg_all_config.md` 与 `_jacg_config/compat.properties` 为准

### 1.52.19. 兼容性检查噪音规则增加直接引用保护

- 决策单元降噪规则 3 增加条件：项目代码直接引用缺失类（`directProjectRefCount > 0`）时不自动降噪，保留在人工确认清单
- 仅 lib jar 引用、且全部缺失类命中内置噪音规则时才自动降噪并分流到预降噪汇总
