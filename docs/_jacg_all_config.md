# 1. 说明

每个配置参数可以通过配置文件或对应的枚举进行修改，效果相同

当前文件代表所有支持的配置参数

# 2. 主要的配置文件参数

## 2.1. _jacg_config/config.properties

- 配置文件枚举类名

ConfigKeyEnum

### 2.1.1. app.name

- 参数说明

```
当前应用的调用关系写入数据库里的表名后缀
留空时使用固定表名 jacg_关键字（无后缀，便于跨项目复用与AI查询）
非空时表名形如 jacg_关键字_app.name（用于多项目共享同一数据库时区分表名）
不能包含字符-，可使用_
```

|描述|内容|
|---|---|
|参数类型|String|
|参数值是否必填|否|
|当前使用参数值||
|参数默认值||
|参数枚举名|CKE_APP_NAME|

### 2.1.2. thread.num

- 参数说明

```
并发处理线程数量/数据源连接池数量
若超过了需要处理的任务数量，会使用任务数量作为线程数量
```

|描述|内容|
|---|---|
|参数类型|Integer|
|参数值是否必填|是|
|当前使用参数值|20|
|参数默认值|20|
|参数枚举名|CKE_THREAD_NUM|

### 2.1.3. db.insert.batch.size

- 参数说明

批量写入数据库时每次插入的数量

|描述|内容|
|---|---|
|参数类型|Integer|
|参数值是否必填|是|
|当前使用参数值|1000|
|参数默认值|1000|
|参数枚举名|CKE_DB_INSERT_BATCH_SIZE|

### 2.1.4. drop.or.truncate.table

- 参数说明

在插入数据库表前，对表执行的清理操作 true: DROP，false: TRUNCATE

|描述|内容|
|---|---|
|参数类型|Boolean|
|参数值是否必填|否|
|当前使用参数值|false|
|参数默认值|false|
|参数枚举名|CKE_DROP_OR_TRUNCATE_TABLE|

### 2.1.5. output.root.path

- 参数说明

```
生成方法完整调用链文件的根目录路径，以"/"或"\\"作为分隔符，末尾是否为分隔符不影响
默认为当前目录
```

|描述|内容|
|---|---|
|参数类型|String|
|参数值是否必填|否|
|当前使用参数值||
|参数默认值||
|参数枚举名|CKE_OUTPUT_ROOT_PATH|

### 2.1.6. output.dir.flag

- 参数说明

```
生成方法完整调用链文件的目录名中的标志
完整目录名使用{app.name}{output.dir.flag}_{当前时间}
默认为空
```

|描述|内容|
|---|---|
|参数类型|String|
|参数值是否必填|否|
|当前使用参数值||
|参数默认值||
|参数枚举名|CKE_OUTPUT_DIR_FLAG|

### 2.1.7. output.dir.name

- 参数说明

```
生成方法完整调用链文件的目录名
非空时优先使用本参数作为目录名，忽略 output.dir.flag
默认为空，使用 output.dir.flag 参数说明的格式
```

|描述|内容|
|---|---|
|参数类型|String|
|参数值是否必填|否|
|当前使用参数值||
|参数默认值||
|参数枚举名|CKE_OUTPUT_DIR_NAME|

### 2.1.8. check.jar.file.updated

- 参数说明

生成方法完整调用链文件时，若发现jar文件内容发生变化是否退出生成，true: 退出生成，false: 继续生成

|描述|内容|
|---|---|
|参数类型|Boolean|
|参数值是否必填|否|
|当前使用参数值|false|
|参数默认值|false|
|参数枚举名|CKE_CHECK_JAR_FILE_UPDATED|

### 2.1.9. skip.write.db.when.jar.not.modified

- 参数说明

需要解析的jar文件没有变化时是否跳过写数据库操作，true：跳过，false：不跳过

|描述|内容|
|---|---|
|参数类型|Boolean|
|参数值是否必填|否|
|当前使用参数值|false|
|参数默认值|false|
|参数枚举名|CKE_SKIP_WRITE_DB_WHEN_JAR_NOT_MODIFIED|

### 2.1.10. call.graph.output.detail

- 参数说明

```
生成方法完整调用链文件时的详细程度
0: 最详细 完整类名+方法名+方法参数+返回类型
1: 详细 完整类名+方法名+方法参数
2: 中等 完整类名+方法名
3: 最简单 简单类名（对于同名类展示完整类名）+方法名
```

|描述|内容|
|---|---|
|参数类型|String|
|参数值是否必填|是|
|当前使用参数值|1|
|参数默认值|1|
|参数枚举名|CKE_CALL_GRAPH_OUTPUT_DETAIL|

### 2.1.11. ignore.dup.callee.in.one.caller

- 参数说明

```
生成向下的方法完整调用链文件时，在一个调用方法中出现多次的被调用方法（包含方法调用业务功能数据），是否忽略
true: 忽略，false: 不忽略
```

|描述|内容|
|---|---|
|参数类型|Boolean|
|参数值是否必填|否|
|当前使用参数值|false|
|参数默认值|false|
|参数枚举名|CKE_IGNORE_DUP_CALLEE_IN_ONE_CALLER|

### 2.1.12. call.graph.gen.stack.other.forms

- 参数说明

使用 FindCallStackTrace 类生成方法调用堆栈文件时，是否生成其他形式的调用堆栈文件，仅当 call.graph.output.detail=0 时支持

|描述|内容|
|---|---|
|参数类型|Boolean|
|参数值是否必填|否|
|当前使用参数值|false|
|参数默认值|false|
|参数枚举名|CKE_CALL_GRAPH_GEN_STACK_OTHER_FORMS|

### 2.1.13. call.graph.gen.json.caller

- 参数说明

生成向下的方法完整调用链文件时，是否输出JSON格式的方法完整调用链文件

|描述|内容|
|---|---|
|参数类型|Boolean|
|参数值是否必填|否|
|当前使用参数值|false|
|参数默认值|false|
|参数枚举名|CKE_CALL_GRAPH_GEN_JSON_CALLER|

### 2.1.14. gen.call.graph.num.limit

- 参数说明

生成方法完整调用链文件时，每个方法允许生成的方法调用数量限制，默认为0，小于等于0代表不限制，若需要限制请设置大于0的值

|描述|内容|
|---|---|
|参数类型|Integer|
|参数值是否必填|否|
|当前使用参数值|0|
|参数默认值|0|
|参数枚举名|CKE_GEN_CALL_GRAPH_NUM_LIMIT|

### 2.1.15. gen.call.graph.depth.limit

- 参数说明

生成方法完整调用链文件时，允许生成的方法完整调用链深度限制，默认为0，小于等于0代表不限制，若需要限制请设置大于0的值

|描述|内容|
|---|---|
|参数类型|Integer|
|参数值是否必填|否|
|当前使用参数值|0|
|参数默认值|0|
|参数枚举名|CKE_GEN_CALL_GRAPH_DEPTH_LIMIT|

### 2.1.16. call.graph.write.to.file

- 参数说明

```
生成方法完整调用链文件时，是否将调用链数据写入文件
不能与 call.graph.return.in.memory 同时设置为false
```

|描述|内容|
|---|---|
|参数类型|Boolean|
|参数值是否必填|否|
|当前使用参数值|true|
|参数默认值|true|
|参数枚举名|CKE_CALL_GRAPH_WRITE_TO_FILE|

### 2.1.17. call.graph.return.in.memory

- 参数说明

```
生成方法完整调用链文件时，是否在内存中返回调用链数据
不能与 call.graph.write.to.file 开关同时设置为false
```

|描述|内容|
|---|---|
|参数类型|Boolean|
|参数值是否必填|否|
|当前使用参数值|false|
|参数默认值|false|
|参数枚举名|CKE_CALL_GRAPH_RETURN_IN_MEMORY|

### 2.1.18. call.graph.file.short.mode

- 参数说明

```
生成方法完整调用链文件时，文件名是否使用更短的模式，以避免超过Windows文件系统支持的长度
若是，则文件名仅包含对应方法的HASH+长度；若否，则文件名还会包含方法的唯一类名及方法名
```

|描述|内容|
|---|---|
|参数类型|Boolean|
|参数值是否必填|否|
|当前使用参数值|false|
|参数默认值|false|
|参数枚举名|CKE_CALL_GRAPH_FILE_SHORT_MODE|

### 2.1.19. parse.spring.aop.info

- 参数说明

解析指定的jar文件时，是否需要对Spring AOP相关信息进行解析

|描述|内容|
|---|---|
|参数类型|Boolean|
|参数值是否必填|否|
|当前使用参数值|false|
|参数默认值|false|
|参数枚举名|CKE_PARSE_SPRING_AOP_INFO|

### 2.1.20. text.to.excel.width.px

- 参数说明

将生成的文本文件转换为 Excel 文件时的宽度像素

|描述|内容|
|---|---|
|参数类型|Integer|
|参数值是否必填|否|
|当前使用参数值|1920|
|参数默认值|1920|
|参数枚举名|CKE_TEXT_TO_EXCEL_WIDTH_PX|

### 2.1.21. el.debug.mode

- 参数说明

是否开启表达式执行调试模式，若开启会在应用日志中输出表达式执行时的详细信息

|描述|内容|
|---|---|
|参数类型|Boolean|
|参数值是否必填|否|
|当前使用参数值|false|
|参数默认值|false|
|参数枚举名|CKE_EL_DEBUG_MODE|

### 2.1.22. el.ignore.data.max.line.num

- 参数说明

EL表达式忽略数据文件的最大行数，默认10万行

|描述|内容|
|---|---|
|参数类型|Integer|
|参数值是否必填|否|
|当前使用参数值|100000|
|参数默认值|100000|
|参数枚举名|CKE_EL_IGNORE_DATA_MAX_LINE_NUM|

### 2.1.23. call.graph.gen.stats

- 参数说明

```
生成调用链时是否开启查询打点统计（任务数/单行边查询次数与耗时/去重被展开方法数/边访问重复率），生成结束后输出统计摘要，用于提速决策
关闭后无统计输出（大项目全量生成时去重方法集合有内存开销，可关闭）
```

|描述|内容|
|---|---|
|参数类型|Boolean|
|参数值是否必填|否|
|当前使用参数值|true|
|参数默认值|true|
|参数枚举名|CKE_CALL_GRAPH_GEN_STATS|

### 2.1.24. parse.thread.num

- 参数说明

```
javacg2并行解析线程数（透传至java-callgraph2的parse.thread.num，默认1=串行；建议4）
大于1时方法内部处理顺序保持不变，生成文件内容与串行一致；jacg默认注册的扩展类已核对满足并行安全
```

|描述|内容|
|---|---|
|参数类型|Integer|
|参数值是否必填|否|
|当前使用参数值|1|
|参数默认值|1|
|参数枚举名|CKE_PARSE_THREAD_NUM|

# 3. 主要的配置文件参数

## 3.1. _jacg_config/config_db.properties

- 配置文件枚举类名

ConfigDbKeyEnum

### 3.1.1. db.use.h2

- 参数说明

是否使用H2数据库，true: 使用，false: 不使用

|描述|内容|
|---|---|
|参数类型|Boolean|
|参数值是否必填|是|
|当前使用参数值|true|
|参数默认值|true|
|参数枚举名|CDKE_DB_USE_H2|

### 3.1.2. db.h2.compact

- 参数说明

```
使用H2数据库时，写库完毕数据库关闭后是否在后台线程异步执行文件收缩（SHUTDOWN COMPACT）
H2写入过程产生的空闲页不会即时回收，大批量写库后文件体积可达实际数据数倍（实测收缩后-87%），异步收缩不增加写库耗时
仅对执行过写操作、非只读、文件大于阈值的H2文件库生效
```

|描述|内容|
|---|---|
|参数类型|Boolean|
|参数值是否必填|是|
|当前使用参数值|true|
|参数默认值|true|
|参数枚举名|CDKE_DB_H2_COMPACT|

### 3.1.3. db.h2.file.path

- 参数说明

```
H2数据库文件路径（仅当使用H2数据库时需要指定），后缀“.mv.db”支持指定，也支持不指定
需要使用绝对路径或相对路径。若指定为相对路径，则需要以 ./ 开头，为相对当前运行的Java应用根目录的相对路径
示例：D:/build/jacg_h2db.mv.db
示例：./build/jacg_h2db.mv.db
示例：D:/build/jacg_h2db
示例：./build/jacg_h2db
```

|描述|内容|
|---|---|
|参数类型|String|
|参数值是否必填|否|
|当前使用参数值|./build/jacg_h2db|
|参数默认值|./build/jacg_h2db|
|参数枚举名|CDKE_DB_H2_FILE_PATH|

### 3.1.4. db.driver.name

- 参数说明

```
数据库配置（仅当使用非H2数据库时需要指定），驱动类名
MySQL 使用 com.mysql.cj.jdbc.Driver
PostgreSQL 使用 org.postgresql.Driver
```

|描述|内容|
|---|---|
|参数类型|String|
|参数值是否必填|否|
|当前使用参数值|com.mysql.cj.jdbc.Driver|
|参数默认值|com.mysql.cj.jdbc.Driver|
|参数枚举名|CDKE_DB_DRIVER_NAME|

### 3.1.5. db.url

- 参数说明

```
数据库配置（仅当使用非H2数据库时需要指定），URL
使用 MySQL 时，url需要指定 rewriteBatchedStatements=true ，开启批量插入，提高效率，默认未开启
使用 PostgreSQL 时，需要指定通过 currentSchema 指定 schema ，如 jdbc:postgresql://x.x.x.x:5432/database?currentSchema=schema&useUnicode=true&characterEncoding=UTF-8
使用 PostgreSQL 时，假如偶尔出现异常“org.postgresql.util.PSQLException: 尝试连线已失败。”，可以在 URL 中指定“sslmode=disable”以禁用 SSL
```

|描述|内容|
|---|---|
|参数类型|String|
|参数值是否必填|否|
|当前使用参数值|jdbc:mysql://x.x.x.x:3306/database?useUnicode=true&characterEncoding=UTF-8&serverTimezone=Asia/Shanghai&rewriteBatchedStatements=true|
|参数默认值|jdbc:mysql://x.x.x.x:3306/database?useUnicode=true&characterEncoding=UTF-8&serverTimezone=Asia/Shanghai&rewriteBatchedStatements=true|
|参数枚举名|CDKE_DB_URL|

### 3.1.6. db.username

- 参数说明

数据库配置（仅当使用非H2数据库时需要指定），用户名

|描述|内容|
|---|---|
|参数类型|String|
|参数值是否必填|否|
|当前使用参数值||
|参数默认值||
|参数枚举名|CDKE_DB_USERNAME|

### 3.1.7. db.password

- 参数说明

数据库配置（仅当使用非H2数据库时需要指定），密码

|描述|内容|
|---|---|
|参数类型|String|
|参数值是否必填|否|
|当前使用参数值||
|参数默认值||
|参数枚举名|CDKE_DB_PASSWORD|

### 3.1.8. db.table.suffix

- 参数说明

数据库表后缀，默认使用空不需要指定

|描述|内容|
|---|---|
|参数类型|String|
|参数值是否必填|否|
|当前使用参数值||
|参数默认值||
|参数枚举名|CDKE_DB_TABLE_SUFFIX|

### 3.1.9. slow.query.switch

- 参数说明

数据库慢查询监控开关，若开启，会在应用日志中打印慢查询相关信息，可搜索“出现慢查询”

|描述|内容|
|---|---|
|参数类型|Boolean|
|参数值是否必填|否|
|当前使用参数值|true|
|参数默认值|true|
|参数枚举名|CDKE_SLOW_QUERY_SWITCH|

### 3.1.10. slow.query.time

- 参数说明

数据库慢查询监控，时间阈值，单位为毫秒，查询耗时大于该值时记录慢查询日志

|描述|内容|
|---|---|
|参数类型|Integer|
|参数值是否必填|否|
|当前使用参数值|200|
|参数默认值|200|
|参数枚举名|CDKE_SLOW_QUERY_TIME|

### 3.1.11. slow.query.row.num

- 参数说明

数据库慢查询监控，查询结果数量阈值，查询结果数量大于该值时记录慢查询日志

|描述|内容|
|---|---|
|参数类型|Integer|
|参数值是否必填|否|
|当前使用参数值|5000|
|参数默认值|5000|
|参数枚举名|CDKE_SLOW_QUERY_ROW_NUM|

# 4. 主要的配置文件参数

## 4.1. _jacg_config/compat.properties

- 配置文件枚举类名

ConfigCompatKeyEnum

### 4.1.1. compat.nodb.mode

- 参数说明

```
无主库模式
nodb=类级/方法级均使用内存索引，并保留解析产物（默认）
nodb-no-retain=同上，但不保留解析产物（methodLevelDb 固定查询不可用）
db=方法级写完整主库（可用任意SQL），类级使用 class-only H2
```

|描述|内容|
|---|---|
|参数类型|String|
|参数值是否必填|否|
|当前使用参数值|nodb|
|参数默认值|nodb|
|参数枚举名|CKE_COMPAT_NODB_MODE|

### 4.1.2. compat.focused.db.keep.num

- 参数说明

```
方法级深挖（focused小库）生成成功后，保留 build 目录下最近的几个小库文件（含本次生成）
小库文件为一次性的方法级H2（291 jar 约500MB），自动深挖每次都会生成新的时间戳文件，长期使用会占用较多磁盘
默认保留3个；设置为0时只保留本次生成的，删除更早的小库
```

|描述|内容|
|---|---|
|参数类型|Integer|
|参数值是否必填|否|
|当前使用参数值|3|
|参数默认值|3|
|参数枚举名|CKE_COMPAT_FOCUSED_DB_KEEP_NUM|

### 4.1.3. compat.noise.rule

- 参数说明

```
兼容性检查的方法/字段级检查是否启用编译器产物噪音规则（动态代理类/access$与lambda$合成方法/枚举values与valueOf/桥接签名差异/常量内联疑似）
启用时命中的记录降级到单独结果文件（b.3/c.3），不进入b.2/c.2人工复核，保留审计痕迹；关闭时行为与旧版一致
```

|描述|内容|
|---|---|
|参数类型|Boolean|
|参数值是否必填|否|
|当前使用参数值|true|
|参数默认值|true|
|参数枚举名|CKE_COMPAT_NOISE_RULE|

### 4.1.4. compat.check.caller.issue

- 参数说明

```
方法级检查是否检查调用方相关问题（private/protected/default 可见性、static 与被调用类型不一致）
关闭时只输出类未找到（b.1）和方法未找到（b.2/b.3），不输出可见性/static 类记录
关闭后结果只覆盖所选问题类型，不代表全量检查；默认开启
```

|描述|内容|
|---|---|
|参数类型|Boolean|
|参数值是否必填|否|
|当前使用参数值|true|
|参数默认值|true|
|参数枚举名|CKE_COMPAT_CHECK_CALLER_ISSUE|

### 4.1.5. compat.output.excel

- 参数说明

```
兼容性检查结果的文本文件是否同时转换为Excel文件
自动化调用/MCP场景通常只需要Markdown/文本结果；关闭后可省去每个非空结果文件的转换耗时
默认开启（与旧版行为一致）
```

|描述|内容|
|---|---|
|参数类型|Boolean|
|参数值是否必填|否|
|当前使用参数值|true|
|参数默认值|true|
|参数枚举名|CKE_COMPAT_OUTPUT_EXCEL|

### 4.1.6. compat.auto.deep.dive

- 参数说明

```
兼容性检查分层聚合后是否对需人工确认的决策单元自动执行focused可达性判定（生成方法级小库并判定"会不会执行到"）
启用时人工确认清单（4.人工确认清单）增加"可达性判定(自动)"列（可达(框架入口)→A/静态不可达→C等），完整判定明细见结果目录focused_db_report.md
成本约每单元13秒（需人工确认单元通常为个位数到几十个）；判定失败不影响检查结果（该列为空）；默认关闭
```

|描述|内容|
|---|---|
|参数类型|Boolean|
|参数值是否必填|否|
|当前使用参数值|false|
|参数默认值|false|
|参数枚举名|CKE_COMPAT_AUTO_DEEP_DIVE|

### 4.1.7. compat.trace.depth.limit

- 参数说明

```
兼容性检查场景：类级依赖链向上追溯与 focused 可达性判定的深度上限，小于等于0代表不限制
默认20
```

|描述|内容|
|---|---|
|参数类型|Integer|
|参数值是否必填|否|
|当前使用参数值|20|
|参数默认值|20|
|参数枚举名|CKE_COMPAT_TRACE_DEPTH_LIMIT|

### 4.1.8. compat.baseline.dir

- 参数说明

```
升级前全量发布包根目录（直接含 jar，或按 compat.package.jar.relative.paths 配置 jar 目录）
配置后对缺失类附加“升级前是否存在”判断：旧包有、新包无 → 升级删除；旧包也无 → 历史遗留
空值表示不启用基线比对；默认空
```

|描述|内容|
|---|---|
|参数类型|String|
|参数值是否必填|否|
|当前使用参数值||
|参数默认值||
|参数枚举名|CKE_COMPAT_BASELINE_DIR|

### 4.1.9. compat.parallel.enable

- 参数说明

```
是否允许兼容性检查准备阶段并行（旧包/新包解压与目录识别等）
默认true；即使开启，执行前也会检查堆/物理内存，不足时自动回退串行
```

|描述|内容|
|---|---|
|参数类型|Boolean|
|参数值是否必填|否|
|当前使用参数值|true|
|参数默认值|true|
|参数枚举名|CKE_COMPAT_PARALLEL_ENABLE|

### 4.1.10. compat.unpack.keep.num

- 参数说明

```
兼容性检查输入包解压目录（_jacg_unpack/<projectId>）保留数量
旧包/新包自动解压后，只保留最近 N 个目录，更早的自动删除
默认3；至少保留本次使用的旧包/新包目录
```

|描述|内容|
|---|---|
|参数类型|Integer|
|参数值是否必填|否|
|当前使用参数值|3|
|参数默认值|3|
|参数枚举名|CKE_COMPAT_UNPACK_KEEP_NUM|

### 4.1.11. compat.package.jar.relative.paths

- 参数说明

```
升级前/后发布包中 jar 所在目录的相对路径（逗号分隔）
如 apps,lib,BOOT-INF/lib；不限定具体目录名，由配置决定
为空时使用发布包根目录（javacg2 递归扫描）；配置的相对路径不存在时回退根目录
默认空
```

|描述|内容|
|---|---|
|参数类型|String|
|参数值是否必填|否|
|当前使用参数值||
|参数默认值||
|参数枚举名|CKE_COMPAT_PACKAGE_JAR_RELATIVE_PATHS|

# 5. 不区分顺序的其他配置参数

## 5.1. _jacg_gen_all_call_graph/method_class_4callee.properties

- 配置文件枚举类名与常量名

OtherConfigFileUseSetEnum.OCFUSE_METHOD_CLASS_4CALLEE

- 参数说明

```
(作用) 生成调用指定类或方法向上的方法完整调用链时的配置文件（每行指定一项配置，可指定多行）
(内容) 指定需要生成的类名，或类名+方法前缀/代码行号
(格式1) {类名}
(格式2) {类名}:{方法名}
(格式3) {类名}:{方法名}({参数})
(格式4) {类名}:{方法名}({参数}):{方法返回类型}
(格式5) {类名}:{代码行号}
(格式说明) 假如只指定了类名，没有指定方法名或代码行号，则处理指定类的全部方法
(格式说明) 假如指定了方法名或代码行号，则处理指定类的对应方法
(格式说明) {类名}可指定简单类名或完整类名；若存在同名类，则需要指定完整类名
(格式说明) {代码行号}用于定位对应的方法，不是控制输出范围；如C:f1()方法代码起止行号范围为{100,203}，则可指定以上范围的任意数字代表需要处理C:f1()方法
(格式说明) {方法返回类型}需要指定完整类型
(格式说明) 假如某个方法是接口中未实现的方法或抽象方法，则不支持指定代码行号的方式，需要指定方法前缀
(示例)
Test1
com.test.Test1
Test1:test
Test1:test(
Test1:test(java.lang.String)
Test1:234
Test1:test(java.lang.String):java.lang.String
```

- 当前使用参数值

```
```

## 5.2. _jacg_gen_all_call_graph/method_class_4caller.properties

- 配置文件枚举类名与常量名

OtherConfigFileUseSetEnum.OCFUSE_METHOD_CLASS_4CALLER

- 参数说明

```
(作用) 生成指定类调用或方法向下的方法完整调用链时的配置文件（每行指定一项配置，可指定多行）
(内容) 指定需要生成的类名+方法前缀/代码行号，可指定起始代码行号、结束代码行号
(格式1) {类名}
(格式2) {类名}:{方法名}
(格式3) {类名}:{方法名}({参数})
(格式4) {类名}:{方法名}({参数}):{方法返回类型}
(格式5) {类名}:{代码行号}
(格式6) 以上格式2~5可后缀 {起始代码行号}-{结束代码行号}，用于控制输出范围
(格式说明) 假如仅指定了{类名}，则会处理对应类的所有方法
(格式说明) {类名}可指定简单类名或完整类名；若存在同名类，则需要指定完整类名
(格式说明) 若存在同名方法，则需要指定方法参数以区分
(格式说明) {代码行号}用于定位对应的方法，不是控制输出范围；如C:f1()方法代码起止行号范围为{100,203}，则可指定以上范围的任意数字代表需要处理C:f1()方法
(格式说明) {起始代码行号}-{结束代码行号}为可选参数，仅向下调用链支持；若不指定则输出指定的整个方法向下的方法完整调用链；若指定则输出方法指定行号范围内向下的方法完整调用链，即 >= 起始代码行号 且 <= 结束代码行号的范围
(格式说明) {方法返回类型}需要指定完整类型
(示例)
Test1
com.test.Test1
Test1:func1
Test1:func1 139-492
Test1:func1(
Test1:func1(java.lang.String)
Test1:func1(java.lang.String) 139-492
com.test.Test1:func1 395-1358
com.test.Test1:func1(
com.test.Test1:func1(java.lang.String)
com.test.Test1:func1(java.lang.String):java.lang.String
com.test.Test1:func1(java.lang.String):java.lang.String 395-1358
Test1:139
Test1:139 139-492
```

- 当前使用参数值

```
```

## 5.3. _jacg_gen_all_call_graph/caller_graph_callee_arg_type_polymorphism.properties

- 配置文件枚举类名与常量名

OtherConfigFileUseSetEnum.OCFUSE_CALLER_GRAPH_CALLEE_ARG_TYPE_POLYMORPHISM

- 参数说明

```
(作用) 生成向下方法完整调用链时，指定哪些方法参数作为被调用对象涉及多态时的类型替换（每行指定一项配置，可指定多行）
(作用) 即对被调用类型使用实际传入的子类类型替换方法参数定义的父类类型
(前提) 使用 java-callgraph2 组件解析方法调用时需要将 parse.method.call.type.value 参数值设置为 true
(限制) 仅支持获取被调用方法被直接调用（没有嵌套多层调用）时的子类类型
(限制) 仅支持调用被调用方法时使用一种子类类型，不支持多种
(格式1) {参数作为被调用对象时需要替换被调用类型的完整方法}={对应的参数序号，从1开始}
(格式2) {参数作为被调用对象时需要替换被调用类型的完整方法}:{方法返回类型}={对应的参数序号，从1开始}
(示例)
a.b.C:f1(int,a.b.Super)=2
a.b.C:f1(int,a.b.Super):java.lang.String=1
```

- 当前使用参数值

```
```

## 5.4. _jacg_business_data_type/business_data_type_show_4ee.properties

- 配置文件枚举类名与常量名

OtherConfigFileUseSetEnum.OCFUSE_BUSINESS_DATA_TYPE_SHOW_4EE

- 参数说明

```
生成向上的方法完整调用链时，指定默认支持的业务功能数据需要显示哪些类型。若不指定则不显示
默认支持的业务功能数据类型参考 DefaultBusinessDataTypeEnum 枚举类，supportEe=true的type
method_call_info
method_arg_generics_type
method_return_generics_type
```

- 当前使用参数值

```
```

## 5.5. _jacg_business_data_type/business_data_type_show_4er.properties

- 配置文件枚举类名与常量名

OtherConfigFileUseSetEnum.OCFUSE_BUSINESS_DATA_TYPE_SHOW_4ER

- 参数说明

```
生成向下的方法完整调用链时，指定默认支持的业务功能数据需要显示哪些类型。若不指定则不显示
默认支持的业务功能数据类型参考 DefaultBusinessDataTypeEnum 枚举类，supportEr=true的type
method_call_info
method_arg_generics_type
method_return_generics_type
mybatis_mysql_table
mybatis_mysql_write_table
```

- 当前使用参数值

```
```

# 6. 区分顺序的其他配置参数

## 6.1. _jacg_find_stack_keyword/find_stack_keyword_4ee.properties

- 配置文件枚举类名与常量名

OtherConfigFileUseListEnum.OCFULE_FIND_STACK_KEYWORD_4EE

- 参数说明

```
生成向上的方法完整调用链文件后，从最底层被调用方法开始向上查找包含指定关键字的方法的调用堆栈时，使用的关键字
每行指定一个关键字，可指定多行
若向上的方法完整调用链文件的某行包含当前配置文件中的某个关键字，则认为找到需要生成调用堆栈的方法
```

- 当前使用参数值

```
```

## 6.2. _jacg_find_stack_keyword/find_stack_keyword_4er.properties

- 配置文件枚举类名与常量名

OtherConfigFileUseListEnum.OCFULE_FIND_STACK_KEYWORD_4ER

- 参数说明

```
生成向下的方法完整调用链文件后，从最顶层调用方法开始向下查找包含指定关键字的方法的调用堆栈时，使用的关键字
每行指定一个关键字，可指定多行
若向下的方法完整调用链文件的某行包含当前配置文件中的某个关键字，则认为找到需要生成调用堆栈的方法
```

- 当前使用参数值

```
```

## 6.3. _jacg_extensions/code_parser.properties

- 配置文件枚举类名与常量名

OtherConfigFileUseListEnum.OCFULE_EXTENSIONS_CODE_PARSER

- 参数说明

```
定义用于对代码进行解析的扩展类完整类名（每行指定一项配置，可指定多行）
需要是 com.adrninistrator.javacg2.extensions.codeparser.CodeParserInterface 接口的实现类
```

- 当前使用参数值

```
```

## 6.4. _jacg_extensions/method_annotation_formatter.properties

- 配置文件枚举类名与常量名

OtherConfigFileUseListEnum.OCFULE_EXTENSIONS_METHOD_ANNOTATION_FORMATTER

- 参数说明

```
定义在生成方法完整调用链时，显示方法注解信息的扩展类完整类名（每行指定一项配置，可指定多行）
需要是 com.adrninistrator.jacg.annotation.formatter.AbstractAnnotationFormatter 类的子类
假如需要显示方法上的注解，请将默认的方法注解处理类 DefaultAnnotationFormatter 在最后指定
假如不需要显示方法上的注解，请将当前参数值置为空
```

- 当前使用参数值

```
com.adrninistrator.jacg.annotation.formatter.SpringMvcRequestMappingFormatter
com.adrninistrator.jacg.annotation.formatter.SpringTransactionalFormatter
com.adrninistrator.jacg.annotation.formatter.DefaultAnnotationFormatter
```

## 6.5. _jacg_extensions/manual_add_method_call1.properties

- 配置文件枚举类名与常量名

OtherConfigFileUseListEnum.OCFULE_EXTENSIONS_MANUAL_ADD_METHOD_CALL1

- 参数说明

```
在此定义人工添加方法调用关系的扩展类完整类名，处理特定的子类与实现类（每行指定一项配置，可指定多行）
需要是 com.adrninistrator.jacg.extensions.manualaddmethodcall.AbstractManualAddMethodCall1 类的子类
```

- 当前使用参数值

```
```

## 6.6. _jacg_extensions/find_stack_keyword_filter.properties

- 配置文件枚举类名与常量名

OtherConfigFileUseListEnum.OCFULE_EXTENSIONS_FIND_STACK_KEYWORD_FILTER

- 参数说明

```
在此定义用于对完整调用链文件生成调用堆栈时使用的过滤器扩展类完整类名，若未指定则使用配置参数中的关键字（每行指定一项配置，可指定多行）
需要是 com.adrninistrator.jacg.extensions.findstackfilter.FindStackKeywordFilterInterface 接口的实现类
```

- 当前使用参数值

```
```

## 6.7. _jacg_extensions/javacg2_method_call_extensions.properties

- 配置文件枚举类名与常量名

OtherConfigFileUseListEnum.OCFULE_EXTENSIONS_JAVACG2_METHOD_CALL

- 参数说明

```
java-callgraph2 组件在处理方法调用时的扩展类（每行指定一项配置，可指定多行）
需要是 com.adrninistrator.javacg2.extensions.methodcall.JavaCG2MethodCallExtensionInterface 接口的实现类
```

- 当前使用参数值

```
```

## 6.8. _jacg_extensions/jacg_method_call_extensions.properties

- 配置文件枚举类名与常量名

OtherConfigFileUseListEnum.OCFULE_EXTENSIONS_JACG_METHOD_CALL

- 参数说明

```
java-all-call-graph 组件在处理方法调用时的扩展类（每行指定一项配置，可指定多行）
需要是 com.adrninistrator.jacg.extensions.methodcall.AbstractJACGMethodCallExtension 类的子类
```

- 当前使用参数值

```
```

## 6.9. _jacg_jar_diff/jar_diff_callee_graph_dir.properties

- 配置文件枚举类名与常量名

OtherConfigFileUseListEnum.OCFULE_JAR_DIFF_CALLEE_GRAPH_DIR

- 参数说明

```
(作用) 指定新旧两个目录，比较其中的不同版本jar文件的方法修改情况，获得发生变化的方法的影响范围（生成向上的方法完整调用链及调用堆栈）
(内容) 第1行指定旧目录路径，第2行指定新目录路径
(示例) build/jar-diff-version-1
(示例) build/jar-diff-version-2
(示例) D:/test/build/jar-diff-version-1
(示例) D:/test/build/jar-diff-version-2
```

- 当前使用参数值

```
```

## 6.10. _jacg_jar_diff/jar_diff_caller_graph_dir.properties

- 配置文件枚举类名与常量名

OtherConfigFileUseListEnum.OCFULE_JAR_DIFF_CALLER_GRAPH_DIR

- 参数说明

```
(作用) 指定新旧两个目录，比较其中的不同版本jar文件的方法修改情况，向下的方法完整调用链
(内容) 第1行指定旧目录路径，第2行指定新目录路径
(示例) build/jar-diff-version-1
(示例) build/jar-diff-version-2
(示例) D:/test/build/jar-diff-version-1
(示例) D:/test/build/jar-diff-version-2
```

- 当前使用参数值

```
```

## 6.11. _jacg_jar_compatibility/other_h2_db_path.properties

- 配置文件枚举类名与常量名

OtherConfigFileUseListEnum.OCFULE_COMPATIBILITY_OTHER_H2_DB_PATH

- 参数说明

```
(作用) 指定检查Jar兼容性时使用的其他H2数据库文件路径
(内容) 指定通过 RunnerWriteDbCompatibilityMode 类生成的H2数据库文件，包含JDK等jar文件中的类、方法信息等
(顺序) JDK的jar文件解析生成的H2数据库文件在最后指定
(示例) build/jacg_h2db_tomcat_compatibility_mode.mv.db
(示例) build/jacg_h2db_jdk_compatibility_mode.mv.db
(示例) D:/jacg_h2db_jdk_compatibility_mode.mv.db
```

- 当前使用参数值

```
```

## 6.12. _jacg_jar_compatibility/organization_package_prefixes.properties

- 配置文件枚举类名与常量名

OtherConfigFileUseListEnum.OCFULE_COMPATIBILITY_ORGANIZATION_PACKAGE_PREFIX

- 参数说明

```
(作用) Jar兼容性检查时，指定组织内部包前缀（每行一个），仅用于“组织内部组件”标签、噪音保护、项目类引用面统计
(格式) {包名前缀}（完整包名前缀，如 com.example. 或 com.example）
(说明) 类完整类名以任一前缀开头即视为组织内部包；不决定项目类范围（项目类范围由 project_class_scope.av 决定）
(说明) 通常只需要配置组织级前缀（如 cn.example），不需要按项目写子包
(示例)
cn.example
```

- 当前使用参数值

```
```

# 7. 表达式配置参数

## 7.1. _jacg_gen_all_call_graph/gen_call_graph_ignore_method_call.av

- 配置文件枚举类名与常量名

ElConfigEnum.ECE_GEN_ALL_CALL_GRAPH_IGNORE_METHOD_CALL

- 参数说明

指定生成方法完整调用链时是否跳过解析特定的方法调用，支持通过方法调用类型、调用方法或被调用方法等判断

- 允许使用的变量

|变量名称|变量类型|变量描述|变量值示例|
|---|---|---|---|
|method_call_type|String|方法调用类型<br>参考 JavaCG2CallTypeEnum 类|VIR INT SPE STA DYN _SPR_ACT_I _SPR_ACT_C _ACT_I _ACT_C _ITF _BSM _LM _RIR1 _RIR2 _CIC1 _CIC2 _TCID1 _TCID2 _TCWRID1 _TCWRID2 _TSR _SCC _CCS _CCS_SPE _CCS_I _CCID _ICID _MA _MAA ILLEGAL|
|er_class_name|String|调用方完整类名|a.b.Class1|
|er_package_name|String|调用方完整包名<br>不会以.结束|a.b|
|er_simple_class_name|String|调用方简单类名|Class1|
|er_method_name|String|调用方方法名<br>不包括括号及方法参数|method1|
|er_method_arg_num|int|调用方方法参数数量|0<br>1|
|er_full_method|String|调用方完整方法<br>包括括号及方法参数|a.b.Class1:method1(int)|
|ee_class_name|String|被调用方完整类名|a.b.Class1|
|ee_package_name|String|被调用方完整包名<br>不会以.结束|a.b|
|ee_simple_class_name|String|被调用方简单类名|Class1|
|ee_method_name|String|被调用方方法名<br>不包括括号及方法参数|method1|
|ee_method_arg_num|int|被调用方方法参数数量|0<br>1|
|ee_full_method|String|被调用方完整方法<br>包括括号及方法参数|a.b.Class1:method1(int)|
|flags_enum|List<String>|方法调用标志枚举<br>指定 MethodCallFlagsEnum 类的常量名称，代表需要处理包含/不包含哪些标志的方法调用<br>如 MCFE_ER_METHOD_ANNOTATION|MCFE_ER_METHOD_ANNOTATION	调用方法有注解<br>MCFE_EE_METHOD_ANNOTATION	被调用方法有注解<br>MCFE_METHOD_CALL_INFO	存在方法调用信息<br>MCFE_EE_ARGS_WITH_GENERICS_TYPE	被调用方法参数存在泛型类型<br>MCFE_ER_ARGS_WITH_GENERICS_TYPE	调用方法参数存在泛型类型<br>MCFE_EE_MYBATIS_MAPPER	被调用方法为Mybatis Mapper<br>MCFE_EE_MYBATIS_MAPPER_WRITE	被调用方法为Mybatis写数据库的Mapper方法<br>MCFE_EE_BUSINESS_DATA	被调用方法存在业务功能数据<br>MCFE_EE_RETURN_WITH_GENERICS_TYPE	被调用方法返回存在泛型类型<br>MCFE_ER_RETURN_WITH_GENERICS_TYPE	调用方法返回存在泛型类型<br>MCFE_EE_DTO_GET_SET_METHOD	被调用方法属于dto的get/set方法|

- 当前使用参数值

```
```

## 7.2. _jacg_spring_aop/spring_aop_ignore_spring_bean_class.av

- 配置文件枚举类名与常量名

ElConfigEnum.ECE_SPRING_AOP_IGNORE_SPRING_BEAN_CLASS

- 参数说明

指定解析Spring AOP影响方法时忽略哪些Spring Bean类，支持指定类名、包名、简单类名

- 允许使用的变量

|变量名称|变量类型|变量描述|变量值示例|
|---|---|---|---|
|class_name|String|完整类名|a.b.Class1|
|package_name|String|完整包名<br>不会以.结束|a.b|
|simple_class_name|String|简单类名|Class1|

- 当前使用参数值

```
```

## 7.3. _jacg_jar_diff/jar_diff_gen_all_call_graph_ignore_callee.av

- 配置文件枚举类名与常量名

ElConfigEnum.ECE_JAR_DIFF_GEN_ALL_CALL_GRAPH_IGNORE_CALLEE

- 参数说明

JarDiff获得发生变化的方法的影响范围时（生成向上的方法完整调用链及调用堆栈），指定发生变化的方法中，需要忽略的方法

- 允许使用的变量

|变量名称|变量类型|变量描述|变量值示例|
|---|---|---|---|
|class_name|String|完整类名|a.b.Class1|
|package_name|String|完整包名<br>不会以.结束|a.b|
|simple_class_name|String|简单类名|Class1|
|method_name|String|方法名<br>不包括括号及方法参数|method1|
|method_arg_num|int|方法参数数量|0<br>1|
|full_method|String|完整方法|a.b.Class1:f1()<br>a.b.Class1:f2(int,java.lang.String)|

- 当前使用参数值

```
```

## 7.4. _jacg_jar_diff/jar_diff_gen_all_call_graph_ignore_caller.av

- 配置文件枚举类名与常量名

ElConfigEnum.ECE_JAR_DIFF_GEN_ALL_CALL_GRAPH_IGNORE_CALLER

- 参数说明

JarDiff获得发生变化的方法向下的方法完整调用链时，指定发生变化的方法中，需要忽略的方法

- 允许使用的变量

|变量名称|变量类型|变量描述|变量值示例|
|---|---|---|---|
|class_name|String|完整类名|a.b.Class1|
|package_name|String|完整包名<br>不会以.结束|a.b|
|simple_class_name|String|简单类名|Class1|
|method_name|String|方法名<br>不包括括号及方法参数|method1|
|method_arg_num|int|方法参数数量|0<br>1|
|full_method|String|完整方法|a.b.Class1:f1()<br>a.b.Class1:f2(int,java.lang.String)|

- 当前使用参数值

```
```

## 7.5. _jacg_jar_compatibility/compatibility_check_ignore_class_reference.av

- 配置文件枚举类名与常量名

ElConfigEnum.ECE_COMPATIBILITY_CHECK_IGNORE_CLASS_REFERENCE

- 参数说明

指定Jar兼容性检查快速模式时是否跳过记录特定的类引用关系

- 允许使用的变量

|变量名称|变量类型|变量描述|变量值示例|
|---|---|---|---|
|er_class_name|String|调用方完整类名|a.b.Class1|
|er_package_name|String|调用方完整包名<br>不会以.结束|a.b|
|er_simple_class_name|String|调用方简单类名|Class1|
|ee_class_name|String|被调用方完整类名|a.b.Class1|
|ee_package_name|String|被调用方完整包名<br>不会以.结束|a.b|
|ee_simple_class_name|String|被调用方简单类名|Class1|

- 当前使用参数值

```
```

## 7.6. _jacg_jar_compatibility/compatibility_check_focus_class_reference.av

- 配置文件枚举类名与常量名

ElConfigEnum.ECE_COMPATIBILITY_CHECK_FOCUS_CLASS_REFERENCE

- 参数说明

指定Jar兼容性检查时的关注范围表达式，引用方/被引用方任一命中即纳入（优先级P2），未命中则过滤；未配置表达式时代表全部关注

- 允许使用的变量

|变量名称|变量类型|变量描述|变量值示例|
|---|---|---|---|
|er_class_name|String|调用方完整类名|a.b.Class1|
|er_package_name|String|调用方完整包名<br>不会以.结束|a.b|
|er_simple_class_name|String|调用方简单类名|Class1|
|ee_class_name|String|被调用方完整类名|a.b.Class1|
|ee_package_name|String|被调用方完整包名<br>不会以.结束|a.b|
|ee_simple_class_name|String|被调用方简单类名|Class1|

- 当前使用参数值

```
```

## 7.7. _jacg_jar_compatibility/compatibility_check_entry_class.av

- 配置文件枚举类名与常量名

ElConfigEnum.ECE_COMPATIBILITY_CHECK_ENTRY_CLASS

- 参数说明

```
指定Jar兼容性检查方法级/字段级结果向上调用链入口类是否满足要求的表达式（如包含关键字），用于确认缺失的方法/字段是否会被调用到
表达式执行结果为true代表入口类满足要求（可能会被调用到），结果文件的"入口类满足要求"列输出满足/不满足
链为空（未追溯到项目类）的记录不执行表达式，列输出链空；未配置表达式时列输出未配置
```

- 允许使用的变量

|变量名称|变量类型|变量描述|变量值示例|
|---|---|---|---|
|entry_class_name|String|Jar兼容性检查向上调用链最顶层入口类的完整类名<br>链为空（未追溯到项目类）时不会使用当前变量|a.b.Class1|
|entry_package_name|String|Jar兼容性检查向上调用链最顶层入口类的完整包名<br>不会以.结束<br>链为空（未追溯到项目类）时不会使用当前变量|a.b|
|entry_simple_class_name|String|Jar兼容性检查向上调用链最顶层入口类的简单类名<br>链为空（未追溯到项目类）时不会使用当前变量|Class1|

- 当前使用参数值

```
```

## 7.8. _jacg_jar_compatibility/project_class_scope.av

- 配置文件枚举类名与常量名

ElConfigEnum.ECE_COMPATIBILITY_PROJECT_CLASS_SCOPE

- 参数说明

```
指定项目类范围表达式；表达式结果为true代表项目类，false代表依赖类
未配置有效表达式时使用内置结构识别（war/Spring Boot/目录/内嵌 lib/`/lib/`）；留空或仅保留注释均视为未配置
表达式非空时完全由表达式决定，不再叠加其他项目类配置
```

- 允许使用的变量

|变量名称|变量类型|变量描述|变量值示例|
|---|---|---|---|
|jar_type|String|jar 类型<br>J=jar，D=目录，JIJ=jar 中的 jar，FJ=fat jar 产物|J<br>JIJ|
|outer_jar_path|String|外层 jar/war 完整路径|D:/app/app.jar|
|outer_jar_name|String|外层 jar/war 文件名|app.jar|
|outer_dir_path|String|外层 jar/war 所在目录完整路径|D:/app/apps|
|outer_dir_name|String|外层 jar/war 所在目录名|apps|
|inner_jar_path|String|内嵌 jar 路径|BOOT-INF/lib/foo.jar|
|inner_jar_name|String|内嵌 jar 文件名|foo.jar|
|inner_dir_name|String|内嵌 jar 所在目录名|lib|
|class_path|String|类在 jar 中的路径|BOOT-INF/classes/com/example/App.class|
|class_name|String|完整类名|a.b.c.App|
|package_name|String|包名|a.b.c|

- 当前使用参数值

```
```

## 7.9. _jacg_jar_compatibility/skip_compiled_project_scope.av

- 配置文件枚举类名与常量名

ElConfigEnum.ECE_COMPATIBILITY_SKIP_COMPILED_PROJECT_SCOPE

- 参数说明

```
指定本次构建中会重新编译的项目类范围表达式；表达式结果为true代表该类作为引用发起方时跳过兼容性检查
只跳过该类发起的引用/调用记录，不改变项目类范围，不跳过被引用类的存在性检查
留空或仅保留注释均视为未配置（不跳过）
```

- 允许使用的变量

|变量名称|变量类型|变量描述|变量值示例|
|---|---|---|---|
|jar_type|String|jar 类型<br>J=jar，D=目录，JIJ=jar 中的 jar，FJ=fat jar 产物|J<br>JIJ|
|outer_jar_path|String|外层 jar/war 完整路径|D:/app/app.jar|
|outer_jar_name|String|外层 jar/war 文件名|app.jar|
|outer_dir_path|String|外层 jar/war 所在目录完整路径|D:/app/apps|
|outer_dir_name|String|外层 jar/war 所在目录名|apps|
|inner_jar_path|String|内嵌 jar 路径|BOOT-INF/lib/foo.jar|
|inner_jar_name|String|内嵌 jar 文件名|foo.jar|
|inner_dir_name|String|内嵌 jar 所在目录名|lib|
|class_path|String|类在 jar 中的路径|BOOT-INF/classes/com/example/App.class|
|class_name|String|完整类名|a.b.c.App|
|package_name|String|包名|a.b.c|

- 当前使用参数值

```
```

