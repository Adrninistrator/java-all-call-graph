# 1. 解析测试代码并将结果写入Neo4j数据库

- 示例类名

```
test.neo4j.runner.Test0WriteData2Neo4j
```

- 示例说明

结果仅写入Neo4j，不写入数据库

# 2. 解析测试代码并将结果写入Neo4j及数据库

- 示例类名

```
test.neo4j.runner.Test0WriteData2Neo4jAndDb
```

# 3. 根据Neo4j的数据生成向下的方法完整调用链

- 示例类名

```
test.neo4j.runner.TestNeo4jRunnerGenAllGraph4Caller
```

# 4. 为指定包中的全部方法生成完整调用链

- 示例类名

```
test.runbycode.callgraph.TestGenAllGraph4CallerByPackage
```

- 示例说明

首先查询指定包中的类的全部方法

再为这些方法生成向下的方法完整调用链

# 5. 生成向下方法完整调用链时，验证方法参数作为被调用对象涉及多态时的类型替换

- 示例类名

```
test.runbycode.callgraph.calleeargtypepolymorphism.TestGenCallerGraphCalleeArgTypePolymorphism
```

# 6. 仅创建数据库表

- 示例类名

```
test.runbycode.createtable.TestCreateTable
```

- 示例说明

不写入数据

# 7. 验证空app.name生成固定H2表名

- 示例类名

```
test.runbycode.db.TestAppNameEmptyH2TableName
```

- 示例说明

默认（未设置app.name）、显式null、显式"" 三种情况

断言生成的H2表名为 jacg_关键字（无 _jacg 后缀）

# 8. H2写入提速验证（autocommit/并发/存储调优）

- 示例类名

```
test.runbycode.db.TestH2WriteSpeedTuning
```

- 示例说明

方案C：关闭autocommit+批次末尾commit

方案D：验证H2最适合的写入并发数

方案F：H2 URL 存储/日志参数调优

# 9. 解析包含重复同名类的代码并将结果写入数据库

- 示例类名

```
test.runbycode.dupclass.TestDupClass
```

- 示例说明

需要先执行 gradle 命令，生成用于比较的示例jar包

gradlew test_gen_diff_jar -Pexample_flag=1

gradlew test_gen_diff_jar -Pexample_flag=2

# 10. 获取直接或间接调用指定方法的入口方法

- 示例类名

```
test.runbycode.extractor.callee.TestExtractCalleeGraphToEntry
```

- 示例说明

首先生成指定方法向上的完整方法链，即获取指定方法的被调用情况

再从这些方法完整调用链中找到对应的入口方法（即向上没有被其他方法调用的方法）

# 11. 获取直接或间接调用指定方法的Spring Controller方法

- 示例类名

```
test.runbycode.extractor.callee.TestExtractCalleeGraphToSPC
```

- 示例说明

首先生成指定方法向上的完整方法链，即获取指定方法的被调用情况

再从这些方法完整调用链向上找到Spring Controller方法

# 12. 获取直接或间接调用指定方法的Spring Controller文件下载方法

- 示例类名

```
test.runbycode.extractor.callee.TestExtractCalleeGraphToSPCFileDownload
```

- 示例说明

首先生成指定方法向上的完整方法链，即获取指定方法的被调用情况

再从这些方法完整调用链向上找到（可能的）Spring Controller文件下载方法

# 13. 获取直接或间接调用指定方法的Spring Controller文件上传方法

- 示例类名

```
test.runbycode.extractor.callee.TestExtractCalleeGraphToSPCFileUpload
```

- 示例说明

首先生成指定方法向上的完整方法链，即获取指定方法的被调用情况

再从这些方法完整调用链向上找到（可能的）Spring Controller文件上传方法

# 14. 获取直接或间接调用指定方法的Spring Controller文件下载方法，支持自定义筛选

- 示例类名

```
test.runbycode.extractor.callee.TestMyCalleeGraphSPCFileDownloadExtractor
```

- 示例说明

首先生成指定方法向上的完整方法链，即获取指定方法的被调用情况

再从这些方法完整调用链向上找到（可能的）Spring Controller文件下载方法

对于需要查找的（可能的）Spring Controller文件下载方法，支持通过自定义处理进行筛选等操作

# 15. 查询指定方法调用了哪些方法

- 示例类名

```
test.runbycode.handler.methodcall.TestQueryCallees
```

- 示例说明

按类名+方法名直接查 method_call，返回被调用方列表

支持简单类名/完整类名；同名类须用完整类名

# 16. 查询谁调用了指定方法

- 示例类名

```
test.runbycode.handler.methodcall.TestQueryCallers
```

- 示例说明

按类名+方法名直接查 method_call，返回调用方列表，外部库方法也能查到（F1 修复）

支持简单类名/完整类名；同名类须用完整类名，简单类名输入会抛出异常

# 17. 按被调用方方法HASH查询方法调用

- 示例类名

```
test.runbycode.handler.methodcall.TestQueryMethodCallByCalleeHash
```

- 示例说明

使用独立缓存 MC_QUERY_MC_BY_CALLEE_HASH（与 queryMethodCallByCalleeMethodWithReturn 的 MC_QUERY_METHOD_CALL_BY_CALLEE_HASH 区分）

适用于已有 methodHash（如来自 queryTopMethods）直接查询的场景

# 18. 查询方法被直接调用的情况

- 示例类名

```
test.runbycode.handler.methodcall.TestQueryNormalMethodCallByCalleeClassMethod
```

- 示例说明

对于指定的类名及方法名，查询这些方法在其他方法中被直接调用的情况（字节码中存在对应的方法调用指令）

查询结果包含相关的调用方法与被调用方法的详情信息

# 19. 查询被调用最多或调用最多的方法

- 示例类名

```
test.runbycode.handler.methodcall.TestQueryTopMethods
```

- 示例说明

byCallee=true: 被调用最多；byCallee=false: 调用最多

按调用次数降序返回，含外部库方法

# 20. 解析代码并将结果写入数据库，对Spring AOP相关信息进行解析

- 示例类名

```
test.runbycode.spring.aop.TestSpringAopRunnerWriteDb
```

- 示例说明

需要先执行 unittest.gradle 中的命令，生成示例jar包： gradlew test_gen_jar

通过代码指定配置参数的主要功能示例

# 21. 解析代码并将结果写入数据库，对Spring AOP相关信息进行解析

- 示例类名

```
test.runbycode.spring.aop.TestSpringAopRunnerWriteDbEl
```

- 示例说明

需要先执行 unittest.gradle 中的命令，生成示例jar包： gradlew test_gen_jar

通过代码指定配置参数的主要功能示例

通过EL表达式指定在处理Spring AOP时需要忽略哪些Spring Bean类

# 22. 通过表达式配置需要处理的XML中的Spring Bean

- 示例类名

```
test.runbycode.spring.bean.TestSpringBeanInXmlRunnerWriteDbEl
```

- 示例说明

支持通过Bean名称、Bean类名、profile进行过滤

## 22.1. 全部都处理

- 示例方法名

```
fixedFalseParseAll
```

## 22.2. 仅处理Bean名称匹配的记录

- 示例方法名

```
onlyHandleBeanNameMatches
```

## 22.3. 仅处理Bean类名匹配的记录

- 示例方法名

```
onlyHandleClassNameMatches
```

## 22.4. 仅处理profile为空的记录

- 示例方法名

```
onlyHandleProfileEmpty
```

## 22.5. 仅处理profile匹配的记录，一级

- 示例方法名

```
onlyHandleProfileMatchesLevelOne
```

## 22.6. 仅处理profile匹配的记录，二级

- 示例方法名

```
onlyHandleProfileMatchesLevelTwo
```

# 23. 解析代码并将结果写入数据库，简单模式

- 示例类名

```
test.runbycodemain.TestRBC0RunnerSimpleWriteDb
```

- 示例说明

处理方法调用时不解析被调用对象和参数可能的类型与值

需要先执行 unittest.gradle 中的命令，生成示例jar包： gradlew test_gen_jar

通过代码指定配置参数的主要功能示例

# 24. 解析代码并将结果写入数据库，使用表达式忽略特定内容

- 示例类名

```
test.runbycodemain.TestRBC0RunnerWriteDbEl
```

- 示例说明

需要先执行 unittest.gradle 中的命令，生成示例jar包： gradlew test_gen_jar

通过代码指定配置参数的主要功能示例

## 24.1. 所有的内容都不解析

- 示例方法名

```
testElFixedTrueParseNone
```

- 示例说明

通过表达式实现

## 24.2. 仅解析jar文件中指定路径下的jar文件

- 示例方法名

```
testElOnlyParseLibJarInJar
```

- 示例说明

通过表达式实现，当jar文件的目录名称不是'lib'，或当jar文件名称以'commons-'开头时才解析

需要先执行以下命令生成包含jar文件的jar文件

gradlew gen_run_jar gen_jar_in_jar

## 24.3. 仅解析jar文件中指定路径下的jar文件

- 示例方法名

```
testElOnlyParseNonLibJarInJar
```

- 示例说明

通过表达式实现，当jar文件的目录名称为'lib'时跳过

需要先执行以下命令生成包含jar文件的jar文件

gradlew gen_run_jar gen_jar_in_jar

## 24.4. 仅解析war文件中指定路径下的jar文件

- 示例方法名

```
testElOnlyParseNonLibJarInWar
```

- 示例说明

通过表达式实现，当jar文件的目录名称为'WEB-INF/lib'时跳过

需要先执行以下命令生成包含jar文件的war文件

gradlew gen_run_jar gen_jar_in_war

## 24.5. 仅解析指定包下的类

- 示例方法名

```
testElOnlyParseSomeClass
```

- 示例说明

通过表达式实现，仅当类的包名以 test.callgraph.methodcall. 开头时不跳过

## 24.6. 仅解析目录中指定路径下指定名称的jar文件

- 示例方法名

```
testElOnlyParseSomeJarInDir
```

- 示例说明

通过表达式实现，仅处理lib中文件名以commons-开头的jar文件

需要先执行以下命令生成包含jar文件的jar文件

gradlew gen_run_jar

## 24.7. 仅解析指定包下的类的方法调用

- 示例方法名

```
testElOnlyParseSomeMethodCall
```

- 示例说明

通过表达式实现，仅当类的包名以 test.callgraph.methodcall. 开头时不跳过

# 25. 解析代码并将结果写入数据库

- 示例类名

```
test.runbycodemain.TestRBC1RunnerWriteDb
```

- 示例说明

需要先执行 unittest.gradle 中的命令，生成示例jar包： gradlew test_gen_jar

通过代码指定配置参数的主要功能示例

# 26. 获得方法向上到包含关键字的调用堆栈

- 示例类名

```
test.runbycodemain.TestRBCFindCallStackTrace4ee
```

- 示例说明

首先会生成指定方法向上的方法完整调用链

通过代码指定配置参数的主要功能示例

# 27. 获得方法向下到包含关键字的调用堆栈

- 示例类名

```
test.runbycodemain.TestRBCFindCallStackTrace4er
```

- 示例说明

首先会生成指定方法向下的方法完整调用链

通过代码指定配置参数的主要功能示例

# 28. 生成指定方法向上的方法完整调用链

- 示例类名

```
test.runbycodemain.TestRBCRunnerGenAllGraph4Callee
```

- 示例说明

通过代码指定配置参数的主要功能示例

## 28.1. 方法完整调用链数据写入文件，也在内存中返回

- 示例方法名

```
testBoth
```

## 28.2. 方法完整调用链数据仅写入文件，示例代码

- 示例方法名

```
testExampleWriteToFile
```

- 示例说明

方法完整调用链数据不在内存中返回

## 28.3. 方法完整调用链数据仅在内存中返回

- 示例方法名

```
testReturnInMemory
```

- 示例说明

方法完整调用链数据不写入文件

## 28.4. 方法完整调用链数据仅在内存中返回，返回多个方法

- 示例方法名

```
testReturnInMemoryMulti
```

- 示例说明

方法完整调用链数据不写入文件

## 28.5. 方法完整调用链数据仅写入文件

- 示例方法名

```
testWriteToFile
```

- 示例说明

方法完整调用链数据不在内存中返回

## 28.6. 方法完整调用链数据仅写入文件，生成文件名使用更短的模式

- 示例方法名

```
testWriteToFileShortName
```

- 示例说明

方法完整调用链数据不在内存中返回

# 29. 生成指定方法向上的方法完整调用链

- 示例类名

```
test.runbycodemain.TestRBCRunnerGenAllGraph4CalleeDetail0
```

- 示例说明

输出方法完整调用链格式使用最详细，包含返回类型

通过代码指定配置参数的主要功能示例

# 30. 生成指定方法向上的方法完整调用链

- 示例类名

```
test.runbycodemain.TestRBCRunnerGenAllGraph4CalleeEmpty
```

- 示例说明

指定的方法未被其他方法调用

通过代码指定配置参数的主要功能示例

# 31. 生成指定方法向上的方法完整调用链

- 示例类名

```
test.runbycodemain.TestRBCRunnerGenAllGraph4CalleeLimitDepth
```

- 示例说明

限制允许生成的方法完整调用链深度限制

通过代码指定配置参数的主要功能示例

## 31.1. 方法完整调用链数据仅在内存中返回

- 示例方法名

```
testReturnInMemory
```

- 示例说明

方法完整调用链数据不写入文件

## 31.2. 方法完整调用链数据仅写入文件

- 示例方法名

```
testWriteToFile
```

- 示例说明

方法完整调用链数据不在内存中返回

# 32. 生成指定方法向上的方法完整调用链

- 示例类名

```
test.runbycodemain.TestRBCRunnerGenAllGraph4CalleeLimitNum
```

- 示例说明

限制每个方法允许生成的方法调用数量限制

通过代码指定配置参数的主要功能示例

## 32.1. 方法完整调用链数据仅在内存中返回

- 示例方法名

```
testReturnInMemory
```

- 示例说明

方法完整调用链数据不写入文件

## 32.2. 方法完整调用链数据仅写入文件

- 示例方法名

```
testWriteToFile
```

- 示例说明

方法完整调用链数据不在内存中返回

# 33. 生成指定方法向上的方法完整调用链

- 示例类名

```
test.runbycodemain.TestRBCRunnerGenAllGraph4CalleeNotFound
```

- 示例说明

指定的方法或类不存在

通过代码指定配置参数的主要功能示例

# 34. 生成指定方法向下的方法完整调用链

- 示例类名

```
test.runbycodemain.TestRBCRunnerGenAllGraph4Caller
```

- 示例说明

通过代码指定配置参数的主要功能示例

## 34.1. 方法完整调用链数据写入文件，也在内存中返回

- 示例方法名

```
testBoth
```

## 34.2. 方法完整调用链数据仅写入文件，示例代码

- 示例方法名

```
testExampleWriteToFile
```

- 示例说明

方法完整调用链数据不在内存中返回

## 34.3. 方法完整调用链数据仅在内存中返回

- 示例方法名

```
testReturnInMemory
```

- 示例说明

方法完整调用链数据不写入文件

## 34.4. 方法完整调用链数据仅在内存中返回，返回多个方法

- 示例方法名

```
testReturnInMemoryMulti
```

- 示例说明

方法完整调用链数据不写入文件

## 34.5. 方法完整调用链数据仅写入文件

- 示例方法名

```
testWriteToFile
```

- 示例说明

方法完整调用链数据不在内存中返回

## 34.6. 方法完整调用链数据仅写入文件，以JSON格式打印Spring Controller的注解属性

- 示例方法名

```
testWriteToFileSPCAnnotationJson
```

- 示例说明

方法完整调用链数据不在内存中返回

## 34.7. 方法完整调用链数据仅写入文件，生成文件名使用更短的模式

- 示例方法名

```
testWriteToFileShortName
```

- 示例说明

方法完整调用链数据不在内存中返回

# 35. 生成指定方法向下的方法完整调用链

- 示例类名

```
test.runbycodemain.TestRBCRunnerGenAllGraph4CallerDetail0
```

- 示例说明

输出方法完整调用链格式使用最详细，包含返回类型

通过代码指定配置参数的主要功能示例

# 36. 生成指定方法向下的方法完整调用链

- 示例类名

```
test.runbycodemain.TestRBCRunnerGenAllGraph4CallerEmpty
```

- 示例说明

指定的方法未调用其他方法

通过代码指定配置参数的主要功能示例

# 37. 生成指定方法向下的方法完整调用链

- 示例类名

```
test.runbycodemain.TestRBCRunnerGenAllGraph4CallerLimitDepth
```

- 示例说明

限制允许生成的方法完整调用链深度限制

通过代码指定配置参数的主要功能示例

## 37.1. 方法完整调用链数据仅在内存中返回

- 示例方法名

```
testReturnInMemory
```

- 示例说明

方法完整调用链数据不写入文件

## 37.2. 方法完整调用链数据仅写入文件

- 示例方法名

```
testWriteToFile
```

- 示例说明

方法完整调用链数据不在内存中返回

# 38. 生成指定方法向下的方法完整调用链

- 示例类名

```
test.runbycodemain.TestRBCRunnerGenAllGraph4CallerLimitNum
```

- 示例说明

限制每个方法允许生成的方法调用数量限制

通过代码指定配置参数的主要功能示例

## 38.1. 方法完整调用链数据仅在内存中返回

- 示例方法名

```
testReturnInMemory
```

- 示例说明

方法完整调用链数据不写入文件

## 38.2. 方法完整调用链数据仅写入文件

- 示例方法名

```
testWriteToFile
```

- 示例说明

方法完整调用链数据不在内存中返回

# 39. 生成指定方法向下的方法完整调用链

- 示例类名

```
test.runbycodemain.TestRBCRunnerGenAllGraph4CallerNotFound
```

- 示例说明

指定的方法或类不存在

通过代码指定配置参数的主要功能示例

# 40. 解析代码并将结果写入文件

- 示例类名

```
test.runbycodemain.TestRBCRunnerWriteCallGraphFile
```

- 示例说明

解析类、方法、方法调用等信息

生成的数据写入文件，但不写入数据库

通过代码指定配置参数的主要功能示例

# 41. Druid解析SQL耗时性能测试

- 示例类名

```
test.runbycodemain.db.TestDruidSqlParsePerformance
```

- 示例说明

循环执行Druid SQL解析，打印执行次数、总耗时、平均耗时，评估SQL注入防护的性能开销

# 42. 获取数据库表名及COMMENT、建表语句、表字段信息（H2数据库）

- 示例类名

```
test.runbycodemain.db.TestGetTableInfoH2Db
```

# 43. 获取数据库表名及COMMENT、建表语句、表字段信息（MySQL数据库）

- 示例类名

```
test.runbycodemain.db.TestGetTableInfoMySQL
```

# 44. 获取数据库表名及COMMENT、建表语句、表字段信息（PostgreSQL数据库）

- 示例类名

```
test.runbycodemain.db.TestGetTableInfoPostgreSQL
```

# 45. 查询任意数据（H2数据库）

- 示例类名

```
test.runbycodemain.db.TestQueryDataH2Db
```

# 46. 查询任意数据（MySQL数据库）

- 示例类名

```
test.runbycodemain.db.TestQueryDataMySQL
```

# 47. 查询任意数据（PostgreSQL数据库）

- 示例类名

```
test.runbycodemain.db.TestQueryDataPostgreSQL
```

# 48. 解析测试代码并将结果写入H2数据库

- 示例类名

```
test.runbycodemain.db.TestUseH2Db
```

# 49. 解析测试代码并将结果写入MySQL数据库

- 示例类名

```
test.runbycodemain.db.TestUseMySQL
```

# 50. 解析测试代码并将结果写入PostgreSQL数据库

- 示例类名

```
test.runbycodemain.db.TestUsePostgreSQL
```

# 51. 分析gen_run_jar生成结果，比较MySQL与H2写入与查询速度

- 示例类名

```
test.runbycodemain.db.TestWriteDbSpeedCompareMySQLAndH2
```

- 示例说明

需要先执行 gradlew gen_run_jar 生成 jar_output_dir 目录（包含 jar/run_jacg.jar 与 lib/依赖jar）

需要本机可访问 MySQL：jdbc:mysql://127.0.0.1:3307/testdb（用户名 test 密码 123456）

将 gen_run_jar 生成的 jar 解析后分别写入 H2 与 MySQL，比较各步骤执行耗时（写入速度）

基于写入的相同数据，使用 jacg 真实的查询模式比较 MySQL 与 H2 的查询性能

