package com.adrninistrator.jacg.compatibility.handler;

import com.adrninistrator.jacg.common.DC;
import com.adrninistrator.jacg.common.enums.DbTableInfoEnum;
import com.adrninistrator.jacg.common.enums.SqlKeyEnum;
import com.adrninistrator.jacg.compatibility.JarKindEnum;
import com.adrninistrator.jacg.compatibility.ProjectClassExpression;
import com.adrninistrator.jacg.compatibility.ProjectClassJudge;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.dboper.DbOperWrapper;
import com.adrninistrator.jacg.dto.annotation.BaseAnnotationAttribute;
import com.adrninistrator.jacg.dto.compatibility.ClassJarInfo;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4ClassInfo;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4JarInfo;
import com.adrninistrator.jacg.handler.annotation.AnnotationHandler;
import com.adrninistrator.jacg.handler.base.BaseHandler;
import com.adrninistrator.jacg.handler.classes.ClassInfoHandler;
import com.adrninistrator.jacg.handler.jarinfo.JarInfoHandler;
import com.adrninistrator.jacg.util.JACGSqlUtil;
import com.adrninistrator.javacg2.util.JavaCG2Util;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * @author adrninistrator
 * @date 2026/8/11
 * @description: 兼容性问题分析的取证查询类（类缺失兼容性研判的底层基础功能）
 * 将研判取证步骤（prompt/依赖库兼容性问题分析优化/04 文档第一部分第 3 节）中的只读 SQL 固化为方法：
 * 功能使用面核查、链节点jar归属标注、按类查注解（条件装配判定）、被引用面统计、类存在性判断、替代类反查
 * 全部方法只读；每个实例绑定一个数据库（主库或某个环境库），环境库反查时按环境库各创建一个实例
 */
public class CompatibilityEvidenceHandler extends BaseHandler {

    // 项目类范围表达式（为空时使用内置结构识别）
    private ProjectClassExpression projectClassExpression;

    public void setProjectClassExpression(ProjectClassExpression projectClassExpression) {
        this.projectClassExpression = projectClassExpression;
    }

    private static final Logger logger = LoggerFactory.getLogger(CompatibilityEvidenceHandler.class);

    // 按类名 IN 分批查询时的每批数量
    private static final int SIMPLE_NAMES_QUERY_BATCH_SIZE = 500;

    private final ClassInfoHandler classInfoHandler;
    private final AnnotationHandler annotationHandler;
    private final JarInfoHandler jarInfoHandler;

    // jar_info 全表缓存（同一实例内数据库只读，结果不变）
    private Map<Integer, WriteDbData4JarInfo> jarInfoMapCache;
    // 类引用计数缓存：key=引用方LIKE模式 + '\t' + 被引用方LIKE模式
    private final Map<String, Long> classReferenceCountCache = new HashMap<>();

    public CompatibilityEvidenceHandler(ConfigureWrapper configureWrapper) {
        super(configureWrapper);
        classInfoHandler = new ClassInfoHandler(dbOperWrapper);
        annotationHandler = new AnnotationHandler(dbOperWrapper);
        jarInfoHandler = new JarInfoHandler(dbOperWrapper);
    }

    public CompatibilityEvidenceHandler(DbOperWrapper dbOperWrapper) {
        super(dbOperWrapper);
        classInfoHandler = new ClassInfoHandler(dbOperWrapper);
        annotationHandler = new AnnotationHandler(dbOperWrapper);
        jarInfoHandler = new JarInfoHandler(dbOperWrapper);
    }

    /**
     * 全部方法只读，使用H2数据库时使用只读模式（避免独占文件锁，允许与检查流程或其他只读查询并行）
     *
     * @return
     */
    @Override
    protected boolean useReadOnlyMode() {
        return true;
    }

    /**
     * 功能使用面核查：统计满足条件的类引用关系数量
     * 用于判断"项目是否真的用了某功能"——返回 0 说明功能未使用，相关缺失记录可降级
     *
     * @param erClassNameLike 引用方完整类名的 LIKE 模式（如组织内部包前缀 "com.example.%"）
     * @param eeClassNameLike 被引用方完整类名的 LIKE 模式（如功能特征类 "%XSSFChart%"）
     * @return 类引用关系数量
     */
    public long countClassReferences(String erClassNameLike, String eeClassNameLike) {
        String cacheKey = erClassNameLike + "\t" + eeClassNameLike;
        Long cachedCount = classReferenceCountCache.get(cacheKey);
        if (cachedCount != null) {
            return cachedCount;
        }
        /*
            性能优化（2026-08-29，修正版）：保持 class_name 列（语义正确——组织内部包前缀在完整类名上，
            简单类名不含包前缀不能用），性能靠 class_reference 新增的 idx_cr_cn 索引解决
            （原无索引 LIKE 全表扫，project-b 实测 206 次共 540 秒；首版误改 simple_class_name 导致计数严重失真已回退）。
         */
        String sql = dbOperWrapper.getCachedSql(SqlKeyEnum.CEH_COUNT_CLASS_REFERENCES);
        if (sql == null) {
            sql = "select count(*) from " + DbTableInfoEnum.DTIE_CLASS_REFERENCE.getTableName() +
                    " where " + DC.CR_CLASS_NAME + " like ?" +
                    " and " + DC.CR_REFERENCED_CLASS_NAME + " like ?";
            sql = dbOperWrapper.cacheSql(SqlKeyEnum.CEH_COUNT_CLASS_REFERENCES, sql);
        }
        Long count = dbOperator.queryObjectOneColumn(sql, Long.class, erClassNameLike, eeClassNameLike);
        long result = count == null ? 0L : count;
        classReferenceCountCache.put(cacheKey, result);
        logger.info("功能使用面核查 引用方模式 {} 被引用方模式 {} 数量 {}", erClassNameLike, eeClassNameLike, result);
        return result;
    }

    // jar_info 全表只加载一次
    private Map<Integer, WriteDbData4JarInfo> getJarInfoMap() {
        if (jarInfoMapCache == null) {
            Map<Integer, WriteDbData4JarInfo> jarInfoMap = new HashMap<>();
            List<WriteDbData4JarInfo> jarInfoList = jarInfoHandler.queryAllJarInfo();
            if (jarInfoList != null) {
                for (WriteDbData4JarInfo jarInfo : jarInfoList) {
                    jarInfoMap.put(jarInfo.getJarNum(), jarInfo);
                }
            }
            jarInfoMapCache = jarInfoMap;
        }
        return jarInfoMapCache;
    }

    /**
     * 被引用面统计：统计指定类被多少条类引用关系引用
     * 用于影响面评估——数量小则影响局限在窄路径，数量大则优先级上调
     *
     * @param referencedClassNameLike 被引用方完整类名的 LIKE 模式（精确类名表示精确统计）
     * @return 类引用关系数量
     */
    public long countReferencingClasses(String referencedClassNameLike) {
        String sql = dbOperWrapper.getCachedSql(SqlKeyEnum.CEH_COUNT_REFERENCING_CLASSES);
        if (sql == null) {
            sql = "select count(*) from " + DbTableInfoEnum.DTIE_CLASS_REFERENCE.getTableName() +
                    " where " + DC.CR_REFERENCED_CLASS_NAME + " like ?";
            sql = dbOperWrapper.cacheSql(SqlKeyEnum.CEH_COUNT_REFERENCING_CLASSES, sql);
        }
        Long count = dbOperator.queryObjectOneColumn(sql, Long.class, referencedClassNameLike);
        long result = count == null ? 0L : count;
        logger.info("被引用面统计 被引用方模式 {} 数量 {}", referencedClassNameLike, result);
        return result;
    }

    /**
     * 按被引用类唯一类名精确统计类引用关系数量（IN 分批，走 referenced_simple_class_name 索引，
     * 用于大数据量库上的影响面统计，避免对未索引列做 LIKE 全表扫描）
     *
     * @param referencedSimpleClassNames 被引用类的唯一类名集合（简单类名；重复同名类时为完整类名）
     * @return 类引用关系数量
     */
    public long countReferencingClassesBySimpleClassNames(Collection<String> referencedSimpleClassNames) {
        if (JavaCG2Util.isCollectionEmpty(referencedSimpleClassNames)) {
            return 0L;
        }
        long totalNum = 0L;
        List<String> nameList = new ArrayList<>(referencedSimpleClassNames);
        // 分批 IN 查询，避免 SQL 过长
        for (int i = 0; i < nameList.size(); i += SIMPLE_NAMES_QUERY_BATCH_SIZE) {
            List<String> batchList = nameList.subList(i, Math.min(i + SIMPLE_NAMES_QUERY_BATCH_SIZE, nameList.size()));
            String sql = dbOperWrapper.getCachedSql(SqlKeyEnum.CEH_COUNT_REFERENCING_BY_SIMPLE_NAMES, batchList.size());
            if (sql == null) {
                sql = "select count(*) from " + DbTableInfoEnum.DTIE_CLASS_REFERENCE.getTableName() +
                        " where " + DC.CR_REFERENCED_SIMPLE_CLASS_NAME + " in " + JACGSqlUtil.genQuestionString(batchList.size());
                sql = dbOperWrapper.cacheSql(SqlKeyEnum.CEH_COUNT_REFERENCING_BY_SIMPLE_NAMES, sql, batchList.size());
            }
            Long count = dbOperator.queryObjectOneColumn(sql, Long.class, batchList.toArray());
            totalNum += count == null ? 0L : count;
        }
        logger.info("被引用面统计（按唯一类名精确） 类数 {} 数量 {}", referencedSimpleClassNames.size(), totalNum);
        return totalNum;
    }

    /**
     * 按完整类名精确统计存在的类数量（IN 分批，走 class_name 索引，用于环境库存在性判定）
     *
     * @param classNames 完整类名集合
     * @return 在当前实例绑定的数据库中存在的类数量
     */
    public long countClassesExistByClassNames(Collection<String> classNames) {
        if (JavaCG2Util.isCollectionEmpty(classNames)) {
            return 0L;
        }
        long totalNum = 0L;
        List<String> nameList = new ArrayList<>(classNames);
        for (int i = 0; i < nameList.size(); i += SIMPLE_NAMES_QUERY_BATCH_SIZE) {
            List<String> batchList = nameList.subList(i, Math.min(i + SIMPLE_NAMES_QUERY_BATCH_SIZE, nameList.size()));
            String sql = dbOperWrapper.getCachedSql(SqlKeyEnum.CEH_COUNT_CLASSES_EXIST_BY_CLASS_NAMES, batchList.size());
            if (sql == null) {
                sql = "select count(*) from " + DbTableInfoEnum.DTIE_CLASS_INFO.getTableName() +
                        " where " + DC.CI_CLASS_NAME + " in " + JACGSqlUtil.genQuestionString(batchList.size());
                sql = dbOperWrapper.cacheSql(SqlKeyEnum.CEH_COUNT_CLASSES_EXIST_BY_CLASS_NAMES, sql, batchList.size());
            }
            Long count = dbOperator.queryObjectOneColumn(sql, Long.class, batchList.toArray());
            totalNum += count == null ? 0L : count;
        }
        logger.info("存在性统计（按完整类名精确） 类数 {} 存在 {}", classNames.size(), totalNum);
        return totalNum;
    }

    /**
     * 按完整类名精确查询存在的类名（IN 分批，走 class_name 索引），用于存在性判定后的提供方反查
     *
     * @param classNames 完整类名集合
     * @param limit      返回数量上限
     * @return 在当前实例绑定的数据库中存在的完整类名列表（不超过 limit）
     */
    public List<String> queryClassNamesExistByClassNames(Collection<String> classNames, int limit) {
        if (JavaCG2Util.isCollectionEmpty(classNames) || limit <= 0) {
            return Collections.emptyList();
        }
        List<String> existClassNames = new ArrayList<>();
        List<String> nameList = new ArrayList<>(classNames);
        for (int i = 0; i < nameList.size() && existClassNames.size() < limit; i += SIMPLE_NAMES_QUERY_BATCH_SIZE) {
            List<String> batchList = nameList.subList(i, Math.min(i + SIMPLE_NAMES_QUERY_BATCH_SIZE, nameList.size()));
            String sql = dbOperWrapper.getCachedSql(SqlKeyEnum.CEH_QUERY_CLASSES_EXIST_BY_CLASS_NAMES, batchList.size());
            if (sql == null) {
                sql = "select " + DC.CI_CLASS_NAME + " from " + DbTableInfoEnum.DTIE_CLASS_INFO.getTableName() +
                        " where " + DC.CI_CLASS_NAME + " in " + JACGSqlUtil.genQuestionString(batchList.size());
                sql = dbOperWrapper.cacheSql(SqlKeyEnum.CEH_QUERY_CLASSES_EXIST_BY_CLASS_NAMES, sql, batchList.size());
            }
            List<String> batchResult = dbOperator.queryListOneColumn(sql, String.class, batchList.toArray());
            if (batchResult != null) {
                for (String className : batchResult) {
                    if (existClassNames.size() >= limit) {
                        break;
                    }
                    existClassNames.add(className);
                }
            }
        }
        return existClassNames;
    }

    /**
     * 查询指定类的jar归属（完整类名或唯一类名均可），用于给依赖链节点标注jar归属、定位版本边界
     *
     * @param classNames 类名列表（支持完整类名或唯一类名）
     * @return 类的jar归属信息列表（查不到的类不返回）
     */
    public List<ClassJarInfo> queryClassJarInfoList(List<String> classNames) {
        if (classNames == null || classNames.isEmpty()) {
            return Collections.emptyList();
        }
        // jar文件序号 → jar文件信息
        Map<Integer, WriteDbData4JarInfo> jarInfoMap = getJarInfoMap();

        List<ClassJarInfo> resultList = new ArrayList<>(classNames.size());
        for (String className : classNames) {
            // 先按完整类名查询，查不到再按唯一类名查询
            WriteDbData4ClassInfo classInfo = classInfoHandler.queryClassInfoByClassName(className);
            if (classInfo == null) {
                classInfo = classInfoHandler.queryClassInfoBySCN(className);
            }
            if (classInfo == null) {
                logger.warn("未查询到类的jar归属 {}", className);
                continue;
            }
            WriteDbData4JarInfo jarInfo = jarInfoMap.get(classInfo.getJarNum());
            resultList.add(new ClassJarInfo(classInfo.getClassName(), classInfo.getSimpleClassName(), classInfo.getJarNum(),
                    jarInfo != null ? jarInfo.getJarFullPath() : null,
                    jarInfo != null ? jarInfo.getJarFileName() : null,
                    jarInfo != null ? jarInfo.getJarType() : null,
                    jarInfo != null ? jarInfo.getInnerJarPath() : null,
                    classInfo.getClassPathInJar()));
        }
        return resultList;
    }

    /**
     * 根据完整类名获取类上的注解信息（判定条件装配 @ConditionalOnClass 等）
     *
     * @param className 完整类名
     * @return key: 注解类名，value: Map（key: 注解属性名称，value: 注解属性）
     */
    public Map<String, Map<String, BaseAnnotationAttribute>> queryClassAnnotationMap(String className) {
        return annotationHandler.queryAnnotationMap4Class(className);
    }

    /**
     * 批量查询类的jar归属（应用jar/lib jar/未知），用于决策单元"顶层入口类"身份标注
     * （见 prompt/依赖库兼容性问题分析优化/12 文^ §3.3）
     * 实现：复用 queryClassJarInfoList 的 class_info→jar_info 查询，按 jar 类型/内嵌路径/classPath 统一判定
     *
     * @param classNames 类名列表（完整类名或唯一类名）
     * @return key: 类名（入参原样），value: jar归属（查不到类时为 UNKNOWN）
     */
    public Map<String, JarKindEnum> queryClassJarKindList(List<String> classNames) {
        Map<String, JarKindEnum> resultMap = new HashMap<>(classNames == null ? 0 : classNames.size() * 2);
        if (JavaCG2Util.isCollectionEmpty(classNames)) {
            return resultMap;
        }
        // 一次查询全部类的jar归属信息（查不到的类不在返回列表中）
        List<ClassJarInfo> jarInfoList = queryClassJarInfoList(classNames);
        Map<String, JarKindEnum> classNameKindMap = new HashMap<>(jarInfoList.size() * 2);
        for (ClassJarInfo jarInfo : jarInfoList) {
            // ClassJarInfo 类名可能返回完整类名（入参唯一类名时），两者都记录，取值时依次匹配
            classNameKindMap.put(jarInfo.getClassName(), ProjectClassJudge.judgeJarKindWithExpression(jarInfo.getJarType(),
                    jarInfo.getJarFullPath(), jarInfo.getInnerJarPath(), jarInfo.getClassPath(), jarInfo.getClassName(),
                    projectClassExpression));
            classNameKindMap.put(jarInfo.getSimpleClassName(), classNameKindMap.get(jarInfo.getClassName()));
        }
        for (String className : classNames) {
            JarKindEnum kind = classNameKindMap.get(className);
            resultMap.put(className, kind != null ? kind : JarKindEnum.UNKNOWN);
        }
        logger.info("查询类jar归属 类数 {} 结果 {}", classNames.size(), resultMap);
        return resultMap;
    }

    /**
     * 判断指定类上是否存在名称包含指定关键字的注解（如 "ConditionalOnClass"、"Conditional"）
     *
     * @param className              完整类名
     * @param annotationNameKeyword 注解类名包含的关键字
     * @return true: 存在
     */
    public boolean checkClassHasAnnotationLike(String className, String annotationNameKeyword) {
        Map<String, Map<String, BaseAnnotationAttribute>> annotationMap = queryClassAnnotationMap(className);
        for (String annotationName : annotationMap.keySet()) {
            if (annotationName.contains(annotationNameKeyword)) {
                logger.info("类 {} 上存在包含关键字 {} 的注解 {}", className, annotationNameKeyword, annotationName);
                return true;
            }
        }
        return false;
    }

    /**
     * 守护判定：查询指定的类（含其外部类）上@ConditionalOnClass注解的属性值，拼接为字符串
     * （与检查结果文件第 2 列同一实现——BaseCompatibilityCheckHandler 已委托到 AnnotationHandler 的公用方法）
     *
     * @param className 完整类名
     * @return 注解属性值拼接的字符串（逗号分隔），无注解时返回空字符串
     */
    public String queryConditionalOnClassValueStr(String className) {
        return annotationHandler.queryConditionalOnClassValueStr(className);
    }

    /**
     * 守护判定：查询指定的类（含其外部类）上@ConditionalOnClass注解的属性值列表
     *
     * @param className 完整类名
     * @return 注解属性值列表
     */
    public List<String> queryConditionalOnClassValueList(String className) {
        return annotationHandler.queryConditionalOnClassValueList(className);
    }

    /**
     * 判断指定类是否存在（在当前实例绑定的数据库中，主库或环境库）
     *
     * @param className 完整类名
     * @return true: 存在
     */
    public boolean checkClassExists(String className) {
        return classInfoHandler.checkExistsByClassName(className);
    }

    /**
     * 按类名 LIKE 模式查询存在的类名列表，用于缺失类的替代/新版反查（通常对环境库执行）
     *
     * @param classNameLike 完整类名的 LIKE 模式（如 "%jakarta.persistence%"）
     * @return 存在的完整类名列表（升序）
     */
    public List<String> queryClassNamesLike(String classNameLike) {
        String sql = dbOperWrapper.getCachedSql(SqlKeyEnum.CEH_QUERY_CLASS_NAMES_LIKE);
        if (sql == null) {
            sql = "select " + DC.CI_CLASS_NAME +
                    " from " + DbTableInfoEnum.DTIE_CLASS_INFO.getTableName() +
                    " where " + DC.CI_CLASS_NAME + " like ?" +
                    " order by " + DC.CI_CLASS_NAME;
            sql = dbOperWrapper.cacheSql(SqlKeyEnum.CEH_QUERY_CLASS_NAMES_LIKE, sql);
        }
        List<String> classNameList = dbOperator.queryListOneColumn(sql, String.class, classNameLike);
        if (classNameList == null) {
            return Collections.emptyList();
        }
        logger.info("类名反查 模式 {} 数量 {}", classNameLike, classNameList.size());
        return classNameList;
    }
}
