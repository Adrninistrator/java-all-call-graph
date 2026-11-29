# 1. Java 应用 JDK 及依赖库兼容问题扫描

## 1.1. 作用

Java 应用在升级 JDK 或依赖库版本后，可能出现依赖库兼容性问题（Jar Hell）：已编译的依赖库引用了新版 JDK 或新版依赖库中已不存在的类、方法、字段，或访问方式发生变化，导致运行时出现以下 Error 类型异常：

```
java.lang.IllegalAccessError
java.lang.IncompatibleClassChangeError
java.lang.NoClassDefFoundError
java.lang.NoSuchFieldError
java.lang.NoSuchMethodError
```

当前工具用于在发布前对上述问题进行扫描，支持检查：

- 被引用但找不到的类
- 有使用但不存在或不允许访问的方法
- 有使用但不存在或不允许访问的字段
- 类名完全相同、但实现不同的重复同名类
- 引用位置（超类/接口、字段类型、方法签名、注解、方法体）
- 方法/字段是否存在项目类调用链，以及最顶层入口类是否满足要求

适用场景：

- JDK 升级（如 JDK8 升级到 JDK11/17/21）前扫描
- 依赖库升级、Spring Boot / Tomcat 等容器升级前扫描
- 发布包（thin jar、Spring Boot fat jar、war、含内嵌 lib 的目录）上线前检查

不覆盖的范围：反射、Class.forName、ServiceLoader、SPI、JNI 等运行期加载方式无法由编译期静态检查保证，相关记录会标记为需要运行期确认（`needs-runtime-check`）。

具体的异常示例可参考 [Java 应用升级 JDK 或依赖库可能遇到的兼容性问题](../other/java_compatibility_error.md)。

## 1.2. 环境依赖

- 使用 JDK8 及以上版本运行
- 使用 H2 本地数据库文件，可不依赖 MySQL 等其他数据库
- 建议预留足够磁盘空间：检查结果、解析中间文件、focused 方法级小库均可能占用较多空间

## 1.3. 使用前准备

### 1.3.1. 指定待检查的 jar 文件

在 `_javacg2_config/jar_dir.properties` 中指定需要检查的 jar/war/jmod 文件或目录，每行一个，可指定多行。

建议只指定保存 jar 的目录（如 `apps`、`lib`、`BOOT-INF/lib`、JDK 的 `jmods`），不要直接指定项目根目录，避免把日志、数据库文件等非 jar 文件复制进合并 jar，导致体积和耗时增加。

### 1.3.2. 生成目标环境库

兼容性检查需要目标环境（JDK、Tomcat、其他运行环境依赖库）的 H2 数据库，用于判断被引用的类、方法、字段在目标环境中是否存在。

生成入口：

```
test.jacg.TestGenEnvH2Db {待解析的 jar 文件或目录路径} {H2 数据库文件路径}
```

示例：

```
# 生成 JDK 环境库（指定 JDK 的 jmods 目录）
test.jacg.TestGenEnvH2Db D:/jdk-17/jmods build/jacg_h2db_jdk_compatibility_mode.mv.db

# 生成 Tomcat 环境库
test.jacg.TestGenEnvH2Db D:/apache-tomcat/lib build/jacg_h2db_tomcat_compatibility_mode.mv.db
```

生成后，在 `_jacg_jar_compatibility/other_h2_db_path.properties` 中按行指定环境库文件路径：

```
build/jacg_h2db_tomcat_compatibility_mode.mv.db
build/jacg_h2db_jdk_compatibility_mode.mv.db
```

注意：JDK 的数据库文件需要放在最后一行。

环境库只需生成一次，后续检查可直接复用；更换目标 JDK 或运行环境时需要重新生成。

### 1.3.3. 配置文件

| 配置文件 | 作用 |
|---|---|
| `_jacg_config/compat.properties` | 兼容性检查参数（见 1.6 节） |
| `_jacg_jar_compatibility/other_h2_db_path.properties` | 目标环境 H2 数据库路径，JDK 库放最后 |
| `_jacg_jar_compatibility/project_class_scope.av` | 项目类范围表达式；未配置时按 war/Spring Boot/目录/内嵌 lib 等结构自动识别 |
| `_jacg_jar_compatibility/skip_compiled_project_scope.av` | 本次构建中会重新编译的项目类表达式；命中时跳过该类作为引用发起方的记录 |
| `_jacg_jar_compatibility/compatibility_check_focus_class_reference.av` | 关注范围表达式；引用方或被引用方任一命中即纳入 P2 |
| `_jacg_jar_compatibility/compatibility_check_ignore_class_reference.av` | 快速模式忽略特定类引用的表达式 |
| `_jacg_jar_compatibility/compatibility_check_entry_class.av` | 方法级检查时判断入口类是否满足要求的表达式 |
| `_jacg_jar_compatibility/organization_package_prefixes.properties` | 组织内部包前缀，用于组织内部组件标签、噪音保护和项目类引用面统计 |

表达式写法与可用变量参考 `_el_example/el_usage.md`、`_el_example/string_compare.md`，各文件头部注释中列出了可用变量和示例。

## 1.4. 执行方式

结果目录为 `_jacg_o_jcc/{应用名}{输出目录标志}_{时间戳}`，每次执行新建一个目录，默认保留最近 5 个结果目录。

### 1.4.1. 快速模式（类级检查）

检查内容：被引用但找不到的类、重复同名类引用。适合先快速扫一遍。

入口类：

```
com.adrninistrator.jacg.compatibility.runner.RunnerJarCompatibilityCheckFast
```

开发验证入口（直接运行 main 方法）：

```
test.jacg.TestRunnerJarCompatibilityCheckFast
```

需要在程序参数中指定 `skip` 时，表示跳过写库步骤，适用于数据库已经写过的场景：

```
test.jacg.TestRunnerJarCompatibilityCheckFast skip
```

执行前需要完成：

1. `_javacg2_config/jar_dir.properties` 指定待检查 jar
2. `_jacg_jar_compatibility/other_h2_db_path.properties` 指定目标环境库
3. 按需配置 `compat.properties` 与 `_jacg_jar_compatibility` 下的表达式

执行结果（位于当前结果目录）：

- `1.被引用的不存在的类信息_人工复核.md`
- `1.被引用的不存在的类信息_链空汇总.md`
- `1.被引用的不存在的类信息_全量.md`
- `a.1.重复同名类信息.md`
- `a.2.包含重复同名类的jar文件.md`

`compat.output.excel=true`（默认）时，非空结果文件会同时转换为同名 `.xlsx` 文件。

### 1.4.2. 完整模式（方法/字段级检查）

检查内容：在类级检查基础上，增加方法、字段、重复同名类中仅部分类存在的 public 方法/字段等检查。

完整模式不解析 jar，需要先写入主库：

1. 参考 [解析 Java 代码并写入数据库](parse_java_to_db.md) 生成主库
2. 兼容性检查建议使用空 `app.name`、空 `db.table.suffix` 的固定表名数据库，避免与常规分析库混用
3. 执行入口类 `com.adrninistrator.jacg.compatibility.runner.RunnerJarCompatibilityCheck`

代码调用示例：

```java
JavaCG2ConfigureWrapper javaCG2ConfigureWrapper = new JavaCG2ConfigureWrapper(false, null);
ConfigureWrapper configureWrapper = new ConfigureWrapper(false, null);
configureWrapper.useEmptyAppNameH2Db();

// 先写入主库
new RunnerWriteDb(javaCG2ConfigureWrapper, configureWrapper).run();

// 执行完整模式检查
RunnerJarCompatibilityCheck runner = new RunnerJarCompatibilityCheck(configureWrapper);
runner.run();
```

执行结果（位于当前结果目录）：

- `a.1.重复同名类信息.md`
- `a.2.包含重复同名类的jar文件.md`
- `a.3.重复同名类中仅部分类存在的public方法、字段.md`
- `b.1.方法调用中被调用类未找到_人工复核.md`
- `b.1.方法调用中被调用类未找到_链空汇总.md`
- `b.1.方法调用中被调用类未找到_全量.md`
- `b.2.被调用方法存在问题_人工复核.md`
- `b.2.被调用方法存在问题_链空汇总.md`
- `b.2.被调用方法存在问题_全量.md`
- `b.3.被调用方法为编译器产物_人工复核.md`
- `b.3.被调用方法为编译器产物_链空汇总.md`
- `b.3.被调用方法为编译器产物_全量.md`
- `c.1.被使用字段所在类未找到.md`
- `c.2.被使用字段存在问题.md`
- `c.3.被使用字段为编译期常量疑似.md`

### 1.4.3. 结果分层聚合

对检查结果做分层统计、决策单元聚合、人工确认清单分流，减少人工查看量。

入口类：

```
com.adrninistrator.jacg.compatibility.runner.RunnerJarCompatibilityCheckTriage
```

开发验证入口：

```
test.jacg.TestRunnerJarCompatibilityCheckTriage
```

可选程序参数：检查结果目录路径。不指定时自动使用当前目录下最新的 `_jacg_o_jcc/{时间戳}` 目录。

生成文件（写入被聚合的结果目录）：

- `0.分析总览.md`
- `2.结果分层统计与决策单元.md`
- `2.决策单元_带预取证.md`
- `3.链空记录按包汇总.tsv`
- `4.人工确认清单.md`
- `5.预降噪与预降级单元汇总.md`

### 1.4.4. 通过 java-all-call-graph-server 使用

也可以通过 [java-all-call-graph-server](https://github.com/Adrninistrator/java-all-call-graph-server) 的 Web 界面或 MCP 工具执行，主要工具如下：

| 工具 | 作用 |
|---|---|
| `create_project` | 创建项目，登记 jar 路径、项目根目录、应用名 |
| `save_project_config` | 保存项目配置，如项目包前缀、jar 列表 |
| `manage_jdk_env_db` | 生成、查询、删除 JDK 环境库 |
| `compat_gen_analysis_pack` | 执行兼容性检查并生成 AI 分析包（`projectId` 必填，可指定 `jdkDir`、`deepDiveUnits`、`methodLevelCheck`、`ignoreEntries`、`skip`、`syncWaitSeconds`） |
| `query_execution_status` | 查询执行状态（`type=compat_check` 时 `projectId` 必填） |
| `query_4callee` / `query_4caller` / `query_db_data` | 查询方法调用关系与数据库数据，跑过方法级检查时可传 `methodLevelDb=true` |
| `compat_result_diff` | 比较两次检查结果，用于忽略项复验 |

注意：首次传入 `jdkDir` 且环境库尚未生成时，本次调用只启动环境库生成任务并返回 `generationExecId`，需要查询 `type=jdk_env_db` 的执行状态，生成完成后再重新执行检查。

## 1.5. 无主库模式与完整写 H2 模式

`compat.nodb.mode` 用于选择检查阶段是否写数据库，三种模式的差异如下：

| 模式 | 类级检查 | 方法级检查 | 解析产物 | 方法级固定查询 | 任意 SQL |
|---|---|---|---|---|---|
| `nodb`（默认） | 内存索引，不写 class-only H2 | 内存索引，不写完整主库 | 保留 | 可用 | 不可用 |
| `nodb-no-retain` | 同上 | 同上 | 不保留 | 不可用 | 不可用 |
| `db` | 写 class-only H2 | 写完整主库 | 不保留 | 可用 | 可用 |

说明：无主库类级检查需要复用方法级解析产物，主要由服务端自动检查流程使用；直接调用 `RunnerJarCompatibilityCheckFast` 且未提供方法级解析产物目录时，类级检查会回退到 class-only H2。

### 1.5.1. 适用场景

| 场景 | 建议模式 |
|---|---|
| 发布前快速扫描，机器内存充足 | `nodb`（默认） |
| 检查后还需要用固定查询查看方法调用关系，或需要复用解析产物 | `nodb` |
| 磁盘空间紧张，只需一次性检查结果，不需要方法级固定查询 | `nodb-no-retain` |
| 需要使用任意 SQL 查询方法级主库，或需要完整主库做二次分析 | `db` |
| 无主库内存索引预检不通过，且机器堆内存无法继续增加 | `db` |
| 需要 `a.3.重复同名类中仅部分类存在的public方法、字段.md` 非空结果 | 1.4.2 完整模式（对完整主库执行） |
| 配置了多个环境库，且类级检查需要同时使用多个环境库 | `db` 或 1.4.2 完整模式；`nodb` 类级只使用第一个环境库 |

### 1.5.2. 限制

- `nodb` / `nodb-no-retain` 的方法级检查使用内存索引，堆内存需求随方法数增长；估算口径为 `256MB + 1.28KB × 方法数`，再乘 1.5 安全系数，约 100 万方法需要 2.3GB 以上估算值，实际建议预留 4GB 以上堆内存。
- 堆内存不足时，检查前的堆预检会失败并提示建议的 `-Xmx` 值，避免加载索引后 OOM；无法增加堆内存时应改用 `db` 模式。
- 无主库模式不支持任意 SQL 查询，只支持内置的固定查询；需要任意 SQL 时使用 `db` 模式。
- `nodb-no-retain` 不保留解析产物，因此方法级固定查询（如 `methodLevelDb=true`）不可用。
- 无主库类级检查目前只使用第一个环境库；配置多个环境库时需要 `db` 模式或 1.4.2 完整模式。
- 无主库类级检查的 `a.3.重复同名类中仅部分类存在的public方法、字段.md` 默认输出为空文件；需要非空结果时使用 1.4.2 完整模式。
- `db` 模式需要写完整主库，执行时间和磁盘占用明显增加（约 290 个 jar 的完整写库约增加 16~21 分钟，具体以实际环境为准）；类级检查仍使用 class-only H2。

## 1.6. 配置参数

`_jacg_config/compat.properties` 中的参数如下：

| 参数 | 默认值 | 作用 |
|---|---|---|
| `compat.nodb.mode` | `nodb` | 无主库模式：`nodb`=类级/方法级使用内存索引并保留解析产物；`nodb-no-retain`=同上但不保留解析产物；`db`=方法级写完整主库（可用任意 SQL），类级使用 class-only H2；适用场景与限制见 1.5 节 |
| `compat.focused.db.keep.num` | `3` | focused 方法级小库保留数量；`0` 表示只保留本次生成的 |
| `compat.noise.rule` | `true` | 是否启用编译器产物噪音规则；命中记录降级到 b.3/c.3 |
| `compat.check.caller.issue` | `true` | 方法级检查是否检查调用方相关问题（可见性、static 与被调用类型不一致） |
| `compat.output.excel` | `true` | 结果文本文件是否同时转换为 Excel |
| `compat.auto.deep.dive` | `false` | 分层聚合后是否对需人工确认的决策单元自动执行 focused 可达性判定 |
| `compat.trace.depth.limit` | `20` | 类级依赖链向上追溯与 focused 可达性判定的深度上限，小于等于 0 不限制 |
| `compat.baseline.dir` | 空 | 升级前全量发布包根目录，用于判断缺失类是升级删除还是历史遗留 |
| `compat.parallel.enable` | `true` | 是否允许检查准备阶段并行（解压、目录识别等），内存不足时自动回退串行 |
| `compat.unpack.keep.num` | `3` | 发布包解压目录保留数量 |
| `compat.package.jar.relative.paths` | 空 | 发布包中 jar 所在目录的相对路径，逗号分隔（如 `apps,lib,BOOT-INF/lib`）；为空时递归扫描发布包根目录 |

## 1.7. 结果文件说明

### 1.7.1. 快速模式结果

| 文件 | 内容 | 建议 |
|---|---|---|
| `1.被引用的不存在的类信息_人工复核.md` | 有正向命中信号且项目类依赖链非空的记录 | 优先查看 |
| `1.被引用的不存在的类信息_链空汇总.md` | 有正向命中信号但项目类依赖链为空的记录 | 抽查 |
| `1.被引用的不存在的类信息_全量.md` | 包含被关注范围表达式过滤掉的记录 | 需要全量核对时查看 |
| `a.1.重复同名类信息.md` | 重复同名类信息 | 检查是否存在同名不同实现的类 |
| `a.2.包含重复同名类的jar文件.md` | 包含重复同名类的 jar 文件 | 定位冲突 jar |

### 1.7.2. 分层聚合结果

| 文件 | 内容 | 建议 |
|---|---|---|
| `0.分析总览.md` | 各优先级、决策单元、预降噪/预降级数量与阅读顺序 | 首先阅读 |
| `2.结果分层统计与决策单元.md` | 分层统计、决策单元汇总、链空按包统计 | 需要定位明细时查看 |
| `2.决策单元_带预取证.md` | 决策单元及预取证信息（守护判定、环境库存在性、jar 归属、噪音类别等） | 人工确认时查看 |
| `3.链空记录按包汇总.tsv` | 链空记录按缺失根包汇总，一行一条 | 抽查 |
| `4.人工确认清单.md` | 需要人工确认的决策单元 | 重点处理 |
| `5.预降噪与预降级单元汇总.md` | 已按噪音规则或条件装配预降噪/预降级的单元 | 抽查即可 |

### 1.7.3. 完整模式结果

| 文件 | 内容 |
|---|---|
| `b.1.*` | 方法调用中被调用类未找到 |
| `b.2.*` | 被调用方法不存在、不可访问，或调用方与被调用方 static/类型不一致 |
| `b.3.*` | 被调用方法为编译器产物（动态代理、合成方法、枚举方法、桥接方法等），默认降级 |
| `c.1.*` | 被使用字段所在类未找到 |
| `c.2.*` | 被使用字段不存在、不可访问，或 static/类型不一致 |
| `c.3.*` | 被使用字段为编译期常量疑似，默认降级 |

### 1.7.4. 结果字段与判读

- 优先级：`P0` 内置高危规则命中；`P1` 框架自动执行相关；`P2` 关注范围表达式直接命中；`P2B` 向上追溯到项目类；`P3` 无命中信号且链空；`FILTERED` 配置了关注范围但未命中且链空。
- 引用位置：`supertype`（超类/接口，链接期）、`field_type`、`method_signature`、`annotation`、`method_body`，多值以逗号分隔。
- 入口类满足要求：`满足`、`不满足`、`链空`、`未配置`。
- 疑似噪音类别：编译期注解、构建元数据、JVM 语言集成、备选容器/传输、框架可选分支、数据库多厂商、可选观测、版本兜底分支。
- focused 可达性判定：可达（框架入口）、可达（应用代码路径）、关键注解缺失、静态不可达（零调用方）、静态证据不足。
- 标记为 `needs-runtime-check` 的记录需要在实际运行环境中通过反射、SPI、JNI 等场景验证。

## 1.8. 结果处理建议

1. 先阅读 `0.分析总览.md`，了解总体数量与阅读顺序。
2. 优先处理 `4.人工确认清单.md`；`5.预降噪与预降级单元汇总.md` 与 `3.链空记录按包汇总.tsv` 抽查即可。
3. 需要查看证据时，结合 `2.决策单元_带预取证.md` 与原始 `b.*`、`c.*`、`1.*` 文件定位。
4. `P0` 记录建议全部确认；`P1/P2/P2B` 结合入口类、引用位置、依赖链和可达性判定决定是否处理。
5. 反射、SPI、JNI 等运行期加载场景需要运行期验证，不能仅依赖静态检查结果。
6. 处理忽略项后，可再次执行检查并使用 `CompatResultDiff` 或服务端 `compat_result_diff` 比较两次结果，确认新增为 0、消失项与忽略范围一致。

## 1.9. 执行耗时参考

以下耗时为经验值，与实际 jar 数量、代码量、机器配置和磁盘性能有关：

| 场景 | 参考耗时 |
|---|---|
| 生成 JDK 环境库（仅类） | 约 6 分钟 |
| 生成 JDK 环境库（兼容模式） | 约 12 分钟 |
| 快速模式首次检查（约 290 个 jar） | 约 4 分钟 |
| 快速模式复跑（jar 未变化） | 约 1.5 分钟 |
| 无主库方法级检查（291 个 jar，6GB 堆） | 约 5 分钟 |
| 无主库方法级检查（391 个 jar，6GB 堆） | 约 9 分钟 |
| 完整主库方法级检查（含写库，291 个 jar） | 约 30 分钟以上 |
| 完整模式复跑 | 约 30~35 分钟 |
| focused 深挖（约 14 个 jar、32 个单元） | 约 3~4 分钟 |
| focused 深挖（7 个单元） | 约 1.5 分钟 |

## 1.10. 常见问题

- 环境库缺失或路径错误：检查 `_jacg_jar_compatibility/other_h2_db_path.properties` 是否存在、路径是否正确，JDK 数据库是否放在最后。
- 检查结果为空或明显偏少：确认 `_javacg2_config/jar_dir.properties` 指定的目录中存在 jar，且 `project_class_scope.av` 未把项目类错误排除。
- 执行前体检失败：日志中搜索“体检项 [FAIL]”，按提示修正配置后重试。
- 不需要 Excel 结果：将 `compat.output.excel` 设置为 `false`。
- 大项目内存不足：增加 JVM 堆内存；无主库模式在索引加载前会进行堆预检并给出建议值。
- 完整模式表名冲突：兼容性检查使用固定表名，主库应使用空 `app.name`、空 `db.table.suffix`，不要与常规分析库共用。
- 结果目录过多：每次执行会新建结果目录，默认只保留最近 5 个；focused 小库保留数量由 `compat.focused.db.keep.num` 控制。