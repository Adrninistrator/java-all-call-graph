# 1. 静态分析MyBatis使用MySQL的表信息

## 1.1. 作用

静态分析完成后，可以查询代码中通过 MyBatis Mapper 操作的 MySQL 表信息，用于分析代码对数据库表的使用场景。

静态分析时会解析 MyBatis Mapper XML 文件与注解中的 SQL 语句，获取使用的表名、SQL 操作类型（增/删/改/查）等信息，写入数据库表 `mybatis_ms_entity`、`mybatis_ms_sql_info`、`mybatis_ms_write_table` 等。

## 1.2. 查询 MyBatis Mapper 方法使用的表信息

使用 `MyBatisMSMapperEntityHandler.queryMyBatisMySqlTableInfo()` 方法，查询指定 Mapper 类的指定方法使用的 MySQL 表信息

```java
MyBatisMSMapperEntityHandler myBatisMSMapperEntityHandler = new MyBatisMSMapperEntityHandler(dbOperWrapper);
MyBatisMSTableInfo myBatisMSTableInfo = myBatisMSMapperEntityHandler.queryMyBatisMySqlTableInfo(mapperClassName, mapperMethodName);
```

参数说明：

- mapperClassName：Mapper 接口完整类名
- mapperMethodName：Mapper 方法名

返回值为 MyBatis MySQL 表信息，包含表名、SQL 操作类型等

## 1.3. 通过 MyBatis Entity 类名查询表名

使用 `MyBatisMSMapperEntityHandler.queryTableNameByMyBatisEntity()` 方法，通过 MyBatis Entity 类名查询对应的 MySQL 表名

```java
MyBatisMSMapperEntityHandler myBatisMSMapperEntityHandler = new MyBatisMSMapperEntityHandler(dbOperWrapper);
String tableName = myBatisMSMapperEntityHandler.queryTableNameByMyBatisEntity(entityClassName);
```

参数说明：

- entityClassName：MyBatis Entity 类完整类名

返回值为对应的 MySQL 表名

## 1.4. 代码示例

参考 `test.runbycode.handler.mybatis.TestMyBatisMSMapperEntityHandler`
