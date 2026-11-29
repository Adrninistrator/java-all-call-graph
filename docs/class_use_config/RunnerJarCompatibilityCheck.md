# 1. RunnerJarCompatibilityCheck

## 1.1. 使用 java-callgraph2 的配置参数

未使用

## 1.2. 使用 java-all-call-graph 的配置参数

以下为各配置参数文件有使用的配置参数

### 1.2.1. _jacg_config/compat.properties

#### 1.2.1.1. compat.baseline.dir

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

#### 1.2.1.2. compat.check.caller.issue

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

#### 1.2.1.3. compat.nodb.mode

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

#### 1.2.1.4. compat.noise.rule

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

#### 1.2.1.5. compat.output.excel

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

#### 1.2.1.6. compat.trace.depth.limit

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

### 1.2.2. _jacg_config/config.properties

#### 1.2.2.1. app.name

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

#### 1.2.2.2. db.insert.batch.size

- 参数说明

批量写入数据库时每次插入的数量

|描述|内容|
|---|---|
|参数类型|Integer|
|参数值是否必填|是|
|当前使用参数值|1000|
|参数默认值|1000|
|参数枚举名|CKE_DB_INSERT_BATCH_SIZE|

#### 1.2.2.3. el.debug.mode

- 参数说明

是否开启表达式执行调试模式，若开启会在应用日志中输出表达式执行时的详细信息

|描述|内容|
|---|---|
|参数类型|Boolean|
|参数值是否必填|否|
|当前使用参数值|false|
|参数默认值|false|
|参数枚举名|CKE_EL_DEBUG_MODE|

#### 1.2.2.4. el.ignore.data.max.line.num

- 参数说明

EL表达式忽略数据文件的最大行数，默认10万行

|描述|内容|
|---|---|
|参数类型|Integer|
|参数值是否必填|否|
|当前使用参数值|100000|
|参数默认值|100000|
|参数枚举名|CKE_EL_IGNORE_DATA_MAX_LINE_NUM|

#### 1.2.2.5. output.dir.flag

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

#### 1.2.2.6. output.dir.name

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

#### 1.2.2.7. output.root.path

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

#### 1.2.2.8. text.to.excel.width.px

- 参数说明

将生成的文本文件转换为 Excel 文件时的宽度像素

|描述|内容|
|---|---|
|参数类型|Integer|
|参数值是否必填|否|
|当前使用参数值|1920|
|参数默认值|1920|
|参数枚举名|CKE_TEXT_TO_EXCEL_WIDTH_PX|

#### 1.2.2.9. thread.num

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

### 1.2.3. _jacg_config/config_db.properties

#### 1.2.3.1. db.driver.name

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

#### 1.2.3.2. db.h2.compact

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

#### 1.2.3.3. db.h2.file.path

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
|当前使用参数值|./build/jacg_h2db_rbc|
|参数默认值|./build/jacg_h2db|
|参数枚举名|CDKE_DB_H2_FILE_PATH|

#### 1.2.3.4. db.password

- 参数说明

数据库配置（仅当使用非H2数据库时需要指定），密码

|描述|内容|
|---|---|
|参数类型|String|
|参数值是否必填|否|
|当前使用参数值||
|参数默认值||
|参数枚举名|CDKE_DB_PASSWORD|

#### 1.2.3.5. db.table.suffix

- 参数说明

数据库表后缀，默认使用空不需要指定

|描述|内容|
|---|---|
|参数类型|String|
|参数值是否必填|否|
|当前使用参数值||
|参数默认值||
|参数枚举名|CDKE_DB_TABLE_SUFFIX|

#### 1.2.3.6. db.url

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

#### 1.2.3.7. db.use.h2

- 参数说明

是否使用H2数据库，true: 使用，false: 不使用

|描述|内容|
|---|---|
|参数类型|Boolean|
|参数值是否必填|是|
|当前使用参数值|true|
|参数默认值|true|
|参数枚举名|CDKE_DB_USE_H2|

#### 1.2.3.8. db.username

- 参数说明

数据库配置（仅当使用非H2数据库时需要指定），用户名

|描述|内容|
|---|---|
|参数类型|String|
|参数值是否必填|否|
|当前使用参数值||
|参数默认值||
|参数枚举名|CDKE_DB_USERNAME|

#### 1.2.3.9. slow.query.row.num

- 参数说明

数据库慢查询监控，查询结果数量阈值，查询结果数量大于该值时记录慢查询日志

|描述|内容|
|---|---|
|参数类型|Integer|
|参数值是否必填|否|
|当前使用参数值|5000|
|参数默认值|5000|
|参数枚举名|CDKE_SLOW_QUERY_ROW_NUM|

#### 1.2.3.10. slow.query.switch

- 参数说明

数据库慢查询监控开关，若开启，会在应用日志中打印慢查询相关信息，可搜索“出现慢查询”

|描述|内容|
|---|---|
|参数类型|Boolean|
|参数值是否必填|否|
|当前使用参数值|true|
|参数默认值|true|
|参数枚举名|CDKE_SLOW_QUERY_SWITCH|

#### 1.2.3.11. slow.query.time

- 参数说明

数据库慢查询监控，时间阈值，单位为毫秒，查询耗时大于该值时记录慢查询日志

|描述|内容|
|---|---|
|参数类型|Integer|
|参数值是否必填|否|
|当前使用参数值|200|
|参数默认值|200|
|参数枚举名|CDKE_SLOW_QUERY_TIME|

### 1.2.4. 使用的不区分顺序的其他配置参数

未使用

### 1.2.5. 使用的区分顺序的其他配置参数

#### 1.2.5.1. _jacg_jar_compatibility/other_h2_db_path.properties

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

### 1.2.6. 使用的表达式配置参数

#### 1.2.6.1. _jacg_jar_compatibility/compatibility_check_ignore_class_reference.av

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

#### 1.2.6.2. _jacg_jar_compatibility/compatibility_check_focus_class_reference.av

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

#### 1.2.6.3. _jacg_jar_compatibility/compatibility_check_entry_class.av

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

