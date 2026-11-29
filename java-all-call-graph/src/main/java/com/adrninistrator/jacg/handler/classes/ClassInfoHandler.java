package com.adrninistrator.jacg.handler.classes;

import com.adrninistrator.jacg.common.DC;
import com.adrninistrator.jacg.common.enums.DbTableInfoEnum;
import com.adrninistrator.jacg.common.enums.SqlKeyEnum;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.dboper.DbOperWrapper;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4ClassInfo;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4ClassName;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4ClassReference;
import com.adrninistrator.jacg.handler.base.BaseHandler;
import com.adrninistrator.jacg.handler.common.enums.ClassInterfaceEnum;
import com.adrninistrator.jacg.util.JACGClassMethodUtil;
import com.adrninistrator.jacg.util.JACGSqlUtil;
import com.adrninistrator.javacg2.dto.accessflag.JavaCG2AccessFlags;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;

/**
 * @author adrninistrator
 * @date 2023/4/13
 * @description: 查询类的信息处理类
 */
public class ClassInfoHandler extends BaseHandler {
    private static final Logger logger = LoggerFactory.getLogger(ClassInfoHandler.class);

    public ClassInfoHandler(ConfigureWrapper configureWrapper) {
        super(configureWrapper);
    }

    public ClassInfoHandler(DbOperWrapper dbOperWrapper) {
        super(dbOperWrapper);
    }

    /**
     * 查询当前库中全部类名（用于类存在性判断的内存集合）
     *
     * @return
     */
    public List<String> queryAllClassName() {
        String sqlKey = "compat_query_all_class_name";
        String sql = dbOperWrapper.getCachedSql(sqlKey);
        if (sql == null) {
            sql = "select " + DC.CI_CLASS_NAME + " from " + DbTableInfoEnum.DTIE_CLASS_INFO.getTableName();
            sql = dbOperWrapper.cacheSql(sqlKey, sql, "queryAllClassName");
        }
        return dbOperator.queryListOneColumn(sql, String.class);
    }

    /**
     * 根据类名判断类是否存在
     *
     * @param className 类名
     * @return
     */
    public boolean checkExistsByClassName(String className) {
        SqlKeyEnum sqlKeyEnum = SqlKeyEnum.CI_CHECK_EXISTS_BY_CLASS_NAME;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select " + DC.CI_CLASS_NAME +
                    " from " + DbTableInfoEnum.DTIE_CLASS_INFO.getTableName() +
                    " where " + DC.CI_CLASS_NAME + " = ?";
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }
        String existedClassName = dbOperator.queryObjectOneColumn(sql, String.class, className);
        return StringUtils.isNotBlank(existedClassName);
    }

    /**
     * 查询以指定关键字结尾的类名信息
     *
     * @param classNameSuffix 类名后缀
     * @return
     */
    public List<WriteDbData4ClassName> queryClassNameEndsWith(String classNameSuffix) {
        SqlKeyEnum sqlKeyEnum = SqlKeyEnum.CN_QUERY_CLASS_LIKE;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select " + JACGSqlUtil.getTableAllColumns(DbTableInfoEnum.DTIE_CLASS_NAME) +
                    " from " + DbTableInfoEnum.DTIE_CLASS_NAME.getTableName() +
                    " where " + DC.CN_SIMPLE_CLASS_NAME + " like concat('%', ?)";
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }
        return dbOperator.queryList(sql, WriteDbData4ClassName.class, classNameSuffix);
    }

    /**
     * 根据完整类名获取对应的类名
     * 假如对应的类不存在，则返回null
     *
     * @param className 完整类名信息
     * @return 完整类名或简单类名，或null
     */
    public String queryExactlySimpleClassName(String className) {
        String simpleClassName = dbOperWrapper.querySimpleClassName(className);
        WriteDbData4ClassName writeDbData4ClassName = queryClassNameDataBySimple(simpleClassName);
        if (writeDbData4ClassName == null || !className.equals(writeDbData4ClassName.getClassName())) {
            logger.warn("指定的类名不存在 {}", className);
            return null;
        }
        return simpleClassName;
    }

    /**
     * 查询指定类名的类名信息
     *
     * @param simpleClassName 完整类名或简单类名
     * @return
     */
    public WriteDbData4ClassName queryClassNameDataBySimple(String simpleClassName) {
        SqlKeyEnum sqlKeyEnum = SqlKeyEnum.CN_QUERY_CLASS_EQUALS;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select " + JACGSqlUtil.getTableAllColumns(DbTableInfoEnum.DTIE_CLASS_NAME) +
                    " from " + DbTableInfoEnum.DTIE_CLASS_NAME.getTableName() +
                    " where " + DC.CN_SIMPLE_CLASS_NAME + " = ?";
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }
        return dbOperator.queryObject(sql, WriteDbData4ClassName.class, simpleClassName);
    }

    /**
     * 根据简单类名查询对应的完整类名
     *
     * @param simpleClassName
     * @return
     */
    public String queryClassNameBySimple(String simpleClassName) {
        WriteDbData4ClassName writeDbData4ClassName = queryClassNameDataBySimple(simpleClassName);
        if (writeDbData4ClassName == null) {
            return null;
        }
        return writeDbData4ClassName.getClassName();
    }

    /**
     * 根据完整类名查询类的JavaCG2AccessFlags对象，可调用方法判断类的属性
     *
     * @param className 完整类名
     * @return 可能为null
     */
    public JavaCG2AccessFlags queryClassJavaCG2AccessFlags(String className) {
        Integer accessFlags = queryClassAccessFlag(className);
        if (accessFlags == null) {
            return null;
        }
        return new JavaCG2AccessFlags(accessFlags);
    }

    /**
     * 根据完整类名查询类的access_flags
     *
     * @param className 完整类名
     * @return 可能为null
     */
    public Integer queryClassAccessFlag(String className) {
        String simpleClassName = dbOperWrapper.querySimpleClassName(className);
        return queryClassAccessFlagBySCN(simpleClassName);
    }

    /**
     * 根据唯一类名查询类的access_flags
     *
     * @param simpleClassName 唯一类名
     * @return 可能为null
     */
    public Integer queryClassAccessFlagBySCN(String simpleClassName) {
        SqlKeyEnum sqlKeyEnum = SqlKeyEnum.CI_QUERY_ACCESS_FLAGS;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select " + DC.CI_ACCESS_FLAGS +
                    " from " + DbTableInfoEnum.DTIE_CLASS_INFO.getTableName() +
                    " where " + DC.CI_SIMPLE_CLASS_NAME + " = ?";
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }
        return dbOperator.queryObjectOneColumn(sql, Integer.class, simpleClassName);
    }

    /**
     * 根据类名查询类的信息
     *
     * @param className
     * @return
     */
    public WriteDbData4ClassInfo queryClassInfoByClassName(String className) {
        SqlKeyEnum sqlKeyEnum = SqlKeyEnum.CI_QUERY_BY_CLASS_NAME;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select " + JACGSqlUtil.getTableAllColumns(DbTableInfoEnum.DTIE_CLASS_INFO) +
                    " from " + DbTableInfoEnum.DTIE_CLASS_INFO.getTableName() +
                    " where " + DC.CI_CLASS_NAME + " = ?" +
                    " limit 1";
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }
        return dbOperator.queryObject(sql, WriteDbData4ClassInfo.class, className);
    }

    /**
     * 根据唯一类名查询类的信息
     *
     * @param simpleClassName 唯一类名
     * @return 可能为null
     */
    public WriteDbData4ClassInfo queryClassInfoBySCN(String simpleClassName) {
        SqlKeyEnum sqlKeyEnum = SqlKeyEnum.CI_QUERY_BY_SIMPLE_CLASS_NAME;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select " + JACGSqlUtil.getTableAllColumns(DbTableInfoEnum.DTIE_CLASS_INFO) +
                    " from " + DbTableInfoEnum.DTIE_CLASS_INFO.getTableName() +
                    " where " + DC.CI_SIMPLE_CLASS_NAME + " = ?" +
                    " limit 1";
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }
        return dbOperator.queryObject(sql, WriteDbData4ClassInfo.class, simpleClassName);
    }

    /**
     * 根据唯一类名查询类的类型
     *
     * @param simpleClassName 唯一类名
     * @return
     */
    public ClassInterfaceEnum queryClassInterfaceEnumBySimple(String simpleClassName) {
        Integer superClassAccessFlags = queryClassAccessFlagBySCN(simpleClassName);
        return JACGClassMethodUtil.getClassInterfaceEnum(superClassAccessFlags);
    }

    /**
     * 根据完整类名查询类的类型
     *
     * @param className 唯一类名
     * @return
     */
    public ClassInterfaceEnum queryClassInterfaceEnum(String className) {
        String simpleClassName = dbOperWrapper.querySimpleClassName(className);
        return queryClassInterfaceEnumBySimple(simpleClassName);
    }

    /**
     * 分页查询类信息
     *
     * @param lastQuery     是否最后一次查询
     * @param startRecordId 起始记录ID
     * @param endRecordId   结束记录ID
     * @return
     */
    public List<WriteDbData4ClassInfo> queryClassesInfoByPage(boolean lastQuery, int startRecordId, int endRecordId) {
        SqlKeyEnum sqlKeyEnum = lastQuery ? SqlKeyEnum.CI_QUERY_ALL_BY_ID : SqlKeyEnum.CI_QUERY_ALL_BY_ID_LAST;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select " + JACGSqlUtil.getTableAllColumns(DbTableInfoEnum.DTIE_CLASS_INFO) +
                    " from " + DbTableInfoEnum.DTIE_CLASS_INFO.getTableName() +
                    " where " + DC.CI_RECORD_ID + " > ?";
            if (!lastQuery) {
                sql += " and " + DC.CI_RECORD_ID + " <= ?";
            }
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }
        List<Object> argList = new ArrayList<>();
        argList.add(startRecordId);
        if (!lastQuery) {
            argList.add(endRecordId);
        }
        return dbOperator.queryList(sql, WriteDbData4ClassInfo.class, argList.toArray());
    }

    /**
     * 根据包名前缀查询对应的类名
     *
     * @param packagePrefix
     * @return
     */
    public List<String> queryClassNameByPackagePrefix(String packagePrefix) {
        SqlKeyEnum sqlKeyEnum = SqlKeyEnum.CI_QUERY_BY_PACKAGE_PREFIX;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select " + DC.CI_CLASS_NAME +
                    " from " + DbTableInfoEnum.DTIE_CLASS_INFO.getTableName() +
                    " where " + DC.CI_CLASS_NAME + " like concat(?, '%')";
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }
        return dbOperator.queryListOneColumn(sql, String.class, packagePrefix);
    }

    /**
     * 通过类名查询被引用的类名信息
     *
     * @param className
     * @return
     */
    public List<WriteDbData4ClassReference> queryReferencedClassInfo(String className) {
        SqlKeyEnum sqlKeyEnum = SqlKeyEnum.CR_QUERY_REFERENCED_CLASS;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select " + JACGSqlUtil.getTableAllColumns(DbTableInfoEnum.DTIE_CLASS_REFERENCE) +
                    " from " + DbTableInfoEnum.DTIE_CLASS_REFERENCE.getTableName() +
                    " where " + DC.CR_SIMPLE_CLASS_NAME + " = ?";
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }
        return dbOperator.queryList(sql, WriteDbData4ClassReference.class, dbOperWrapper.querySimpleClassName(className));
    }

    /**
     * 查询指定类依赖（引用）的类名列表，用于生成向下的类依赖关系树
     * 同时查询类引用关系表与重复同名类引用关系表，结果去重并排序
     *
     * @param simpleClassName 唯一类名（简单类名；重复同名类时为完整类名）
     * @return 被引用类的唯一类名列表
     */
    public List<String> queryReferencedClasses(String simpleClassName) {
        Set<String> referencedClassNameSet = new TreeSet<>();
        // 查询类引用关系表
        addClassDependency(DbTableInfoEnum.DTIE_CLASS_REFERENCE, SqlKeyEnum.CR_QUERY_RSCN_BY_SCN,
                DC.CR_REFERENCED_SIMPLE_CLASS_NAME, DC.CR_SIMPLE_CLASS_NAME, simpleClassName, referencedClassNameSet);
        // 查询重复同名类引用关系表
        addClassDependency(DbTableInfoEnum.DTIE_DUP_CLASS_REFERENCE, SqlKeyEnum.DCR_QUERY_RSCN_BY_SCN,
                DC.CR_REFERENCED_SIMPLE_CLASS_NAME, DC.CR_SIMPLE_CLASS_NAME, simpleClassName, referencedClassNameSet);
        return new ArrayList<>(referencedClassNameSet);
    }

    /**
     * 查询依赖（引用）指定类的类名列表，用于生成向上的类依赖关系树
     * 同时查询类引用关系表与重复同名类引用关系表，结果去重并排序
     *
     * @param referencedSimpleClassName 被引用类的唯一类名（简单类名；重复同名类时为完整类名）
     * @return 引用方的唯一类名列表
     */
    public List<String> queryReferencingClasses(String referencedSimpleClassName) {
        Set<String> classNameSet = new TreeSet<>();
        // 查询类引用关系表
        addClassDependency(DbTableInfoEnum.DTIE_CLASS_REFERENCE, SqlKeyEnum.CR_QUERY_SCN_BY_RSCN,
                DC.CR_SIMPLE_CLASS_NAME, DC.CR_REFERENCED_SIMPLE_CLASS_NAME, referencedSimpleClassName, classNameSet);
        // 查询重复同名类引用关系表
        addClassDependency(DbTableInfoEnum.DTIE_DUP_CLASS_REFERENCE, SqlKeyEnum.DCR_QUERY_SCN_BY_RSCN,
                DC.CR_SIMPLE_CLASS_NAME, DC.CR_REFERENCED_SIMPLE_CLASS_NAME, referencedSimpleClassName, classNameSet);
        return new ArrayList<>(classNameSet);
    }

    // 从指定的类引用关系表查询一列去重数据并加入Set
    private void addClassDependency(DbTableInfoEnum dbTableInfoEnum, SqlKeyEnum sqlKeyEnum,
                                    String selectColumn, String whereColumn, String uniqueClassName, Set<String> classNameSet) {
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select distinct(" + selectColumn + ")" +
                    " from " + dbTableInfoEnum.getTableName() +
                    " where " + whereColumn + " = ?";
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }
        List<String> classNameList = dbOperator.queryListOneColumn(sql, String.class, uniqueClassName);
        if (classNameList != null) {
            classNameSet.addAll(classNameList);
        }
    }

    /**
     * 查询指定类依赖（引用）的类名及完整类名，用于生成向下的类依赖关系树（完整类名形式）
     * 同时查询类引用关系表与重复同名类引用关系表，结果按唯一类名去重并排序
     *
     * @param simpleClassName 唯一类名（简单类名；重复同名类时为完整类名）
     * @return key: 被引用类的唯一类名，value: 被引用类的完整类名
     */
    public Map<String, String> queryReferencedClassesWithFullName(String simpleClassName) {
        Map<String, String> referencedClassNameMap = new TreeMap<>();
        // 查询类引用关系表
        addClassDependencyWithFullName(DbTableInfoEnum.DTIE_CLASS_REFERENCE, SqlKeyEnum.CR_QUERY_RSCN_RCN_BY_SCN,
                DC.CR_REFERENCED_SIMPLE_CLASS_NAME, DC.CR_REFERENCED_CLASS_NAME, DC.CR_SIMPLE_CLASS_NAME, simpleClassName, referencedClassNameMap);
        // 查询重复同名类引用关系表
        addClassDependencyWithFullName(DbTableInfoEnum.DTIE_DUP_CLASS_REFERENCE, SqlKeyEnum.DCR_QUERY_RSCN_RCN_BY_SCN,
                DC.CR_REFERENCED_SIMPLE_CLASS_NAME, DC.CR_REFERENCED_CLASS_NAME, DC.CR_SIMPLE_CLASS_NAME, simpleClassName, referencedClassNameMap);
        return referencedClassNameMap;
    }

    /**
     * 一次性查询全部类引用关系（唯一类名与完整类名），语义与逐类调用 queryReferencedClassesWithFullName 一致
     * 用于类向上追溯的全局预计算：查询次数从“每个类一次”降为“两张表各一次”，避免对大规模主库逐类查询
     *
     * @return key: 引用方唯一类名，value: key 被引用方唯一类名，value 被引用方完整类名
     */
    public Map<String, Map<String, String>> queryAllReferencedClassesWithFullName() {
        Map<String, Map<String, String>> referencedClassMap = new HashMap<>();
        queryAllReferencedClassesWithFullName(DbTableInfoEnum.DTIE_CLASS_REFERENCE, referencedClassMap);
        queryAllReferencedClassesWithFullName(DbTableInfoEnum.DTIE_DUP_CLASS_REFERENCE, referencedClassMap);
        return referencedClassMap;
    }

    private void queryAllReferencedClassesWithFullName(DbTableInfoEnum dbTableInfoEnum, Map<String, Map<String, String>> referencedClassMap) {
        String tableName = JACGSqlUtil.replaceFlagInSql(dbTableInfoEnum.getTableName(), dbOperator.getAppName(), dbOperator.getTableSuffix());
        String sql = "select " + JACGSqlUtil.joinColumns(DC.CR_SIMPLE_CLASS_NAME, DC.CR_REFERENCED_SIMPLE_CLASS_NAME, DC.CR_REFERENCED_CLASS_NAME) +
                " from " + tableName;
        dbOperator.getJdbcTemplate().query(sql, rs -> {
            String simpleClassName = rs.getString(1);
            String referencedSimpleClassName = rs.getString(2);
            String referencedClassName = rs.getString(3);
            if (simpleClassName == null || referencedSimpleClassName == null || referencedClassName == null) {
                return;
            }
            referencedClassMap.computeIfAbsent(simpleClassName, k -> new TreeMap<>()).put(referencedSimpleClassName, referencedClassName);
        });
    }

    /**
     * 查询依赖（引用）指定类的类名及完整类名，用于生成向上的类依赖关系树（完整类名形式）
     * 同时查询类引用关系表与重复同名类引用关系表，结果按唯一类名去重并排序
     *
     * @param referencedSimpleClassName 被引用类的唯一类名（简单类名；重复同名类时为完整类名）
     * @return key: 引用方的唯一类名，value: 引用方的完整类名
     */
    public Map<String, String> queryReferencingClassesWithFullName(String referencedSimpleClassName) {
        Map<String, String> classNameMap = new TreeMap<>();
        // 查询类引用关系表
        addClassDependencyWithFullName(DbTableInfoEnum.DTIE_CLASS_REFERENCE, SqlKeyEnum.CR_QUERY_SCN_CN_BY_RSCN,
                DC.CR_SIMPLE_CLASS_NAME, DC.CR_CLASS_NAME, DC.CR_REFERENCED_SIMPLE_CLASS_NAME, referencedSimpleClassName, classNameMap);
        // 查询重复同名类引用关系表
        addClassDependencyWithFullName(DbTableInfoEnum.DTIE_DUP_CLASS_REFERENCE, SqlKeyEnum.DCR_QUERY_SCN_CN_BY_RSCN,
                DC.CR_SIMPLE_CLASS_NAME, DC.CR_CLASS_NAME, DC.CR_REFERENCED_SIMPLE_CLASS_NAME, referencedSimpleClassName, classNameMap);
        return classNameMap;
    }

    // 从指定的类引用关系表查询唯一类名与完整类名两列去重数据并加入Map
    private void addClassDependencyWithFullName(DbTableInfoEnum dbTableInfoEnum, SqlKeyEnum sqlKeyEnum,
                                                String simpleColumn, String fullColumn, String whereColumn, String uniqueClassName,
                                                Map<String, String> classNameMap) {
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select distinct " + JACGSqlUtil.joinColumns(simpleColumn, fullColumn) +
                    " from " + dbTableInfoEnum.getTableName() +
                    " where " + whereColumn + " = ?";
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }
        List<Map<String, Object>> resultList = dbOperator.getJdbcTemplate().queryForList(sql, uniqueClassName);
        if (resultList == null) {
            return;
        }
        for (Map<String, Object> result : resultList) {
            Object simpleClassNameObj = result.get(simpleColumn);
            Object fullClassNameObj = result.get(fullColumn);
            if (simpleClassNameObj == null || fullClassNameObj == null) {
                continue;
            }
            classNameMap.put(simpleClassNameObj.toString(), fullClassNameObj.toString());
        }
    }

    /**
     * 查询指定包名前缀的全部类信息
     *
     * @param packagePrefix 包名前缀
     * @return
     */
    public List<WriteDbData4ClassInfo> queryClassInfoByPackagePrefix(String packagePrefix) {
        SqlKeyEnum sqlKeyEnum = SqlKeyEnum.CI_QUERY_CLASS_INFO_BY_PACKAGE_PREFIX;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select " + JACGSqlUtil.joinColumns(DC.CI_SIMPLE_CLASS_NAME, DC.CI_CLASS_NAME, DC.CI_JAR_NUM) +
                    " from " + DbTableInfoEnum.DTIE_CLASS_INFO.getTableName() +
                    " where " + DC.CI_CLASS_NAME + " like concat(?, '%')" +
                    // 稳定排序：向上追溯 BFS 种子顺序需可复现（文件版按同一顺序构建，保证链 tie-break 一致）
                    " order by " + DC.CI_SIMPLE_CLASS_NAME;
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }
        return dbOperator.queryList(sql, WriteDbData4ClassInfo.class, packagePrefix);
    }

    /**
     * 查询指定jar文件序号中的全部类信息
     *
     * @param jarNumSet jar文件序号集合
     * @return
     */
    public List<WriteDbData4ClassInfo> queryClassInfoByJarNums(Set<Integer> jarNumSet) {
        if (jarNumSet == null || jarNumSet.isEmpty()) {
            // 空集合避免生成非法的 IN () 语句
            return new ArrayList<>();
        }
        SqlKeyEnum sqlKeyEnum = SqlKeyEnum.CI_QUERY_BY_JAR_NUMS;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select " + JACGSqlUtil.joinColumns(DC.CI_SIMPLE_CLASS_NAME, DC.CI_CLASS_NAME, DC.CI_JAR_NUM) +
                    " from " + DbTableInfoEnum.DTIE_CLASS_INFO.getTableName();
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }
        // jar文件序号为数字，直接拼接IN条件（不存在注入风险）
        StringBuilder jarNums = new StringBuilder();
        for (Integer jarNum : jarNumSet) {
            if (jarNums.length() > 0) {
                jarNums.append(",");
            }
            jarNums.append(jarNum);
        }
        return dbOperator.queryList(sql + " where " + DC.CI_JAR_NUM + " in (" + jarNums + ")"
                + " order by " + DC.CI_SIMPLE_CLASS_NAME, WriteDbData4ClassInfo.class);
    }

    /**
     * 通过类名查询重复同名类信息
     *
     * @param className
     * @return
     */
    public List<WriteDbData4ClassInfo> queryDupClasByClassName(String className) {
        SqlKeyEnum sqlKeyEnum = SqlKeyEnum.DCI_QUERY_BY_CLASS_NAME;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select " + JACGSqlUtil.getTableAllColumns(DbTableInfoEnum.DTIE_DUP_CLASS_INFO) +
                    " from " + DbTableInfoEnum.DTIE_DUP_CLASS_INFO.getTableName() +
                    " where " + DC.CI_CLASS_NAME + " = ?";
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }
        return dbOperator.queryList(sql, WriteDbData4ClassInfo.class, className);
    }

    /**
     * 查询内部类所在的外部类名
     *
     * @param innerClassName
     * @return
     */
    public String queryOuterClass(String innerClassName) {
        SqlKeyEnum sqlKeyEnum = SqlKeyEnum.IC_QUERY_BY_INNER;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select " + DC.IC_OUTER_CLASS_NAME +
                    " from " + DbTableInfoEnum.DTIE_INNER_CLASS.getTableName() +
                    " where " + DC.IC_INNER_SIMPLE_CLASS_NAME + " = ?";
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }
        return dbOperator.queryObjectOneColumn(sql, String.class, dbOperWrapper.querySimpleClassName(innerClassName));
    }

    /**
     * 查询内部类所在的所有外部类名
     *
     * @param innerClassName
     * @return
     */
    public List<String> queryAllOuterClass(String innerClassName) {
        List<String> allOuterClassNameList = new ArrayList<>();
        String currentClassName = innerClassName;
        while (true) {
            String outerClassName = queryOuterClass(currentClassName);
            if (outerClassName == null) {
                break;
            }
            allOuterClassNameList.add(outerClassName);
            currentClassName = outerClassName;
        }
        return allOuterClassNameList;
    }

    /**
     * 检查outerClassName是否是innerClassName直接或间接的外部类
     *
     * @param innerClassName
     * @param outerClassName
     * @return
     */
    public boolean checkInnerOuterClass(String innerClassName, String outerClassName) {
        List<String> allOuterClassNameList = queryAllOuterClass(innerClassName);
        return allOuterClassNameList.contains(outerClassName);
    }

    /**
     * 检查是否满足以下条件
     * 1. className1是否是className2直接或间接的外部类
     * 2. className2是否是className1直接或间接的外部类
     * 3. className1、className2是否是同一个类的内部类
     *
     * @param className1
     * @param className2
     * @return
     */
    public boolean checkInnerClassAny(String className1, String className2) {
        // 检查两个类是否是直接或间接的外部类/内部类
        if (checkInnerOuterClass(className1, className2) || checkInnerOuterClass(className2, className1)) {
            return true;
        }
        // 检查两个类是否是同一个类的内部类
        List<String> allOuterClassNameList1 = queryAllOuterClass(className1);
        List<String> allOuterClassNameList2 = queryAllOuterClass(className2);
        for (String outerClassName1 : allOuterClassNameList1) {
            if (allOuterClassNameList2.contains(outerClassName1)) {
                return true;
            }
        }
        return false;
    }
}
