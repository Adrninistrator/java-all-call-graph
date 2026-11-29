package com.adrninistrator.jacg.handler.annotation;

import com.adrninistrator.jacg.annotation.util.AnnotationAttributesParseUtil;
import com.adrninistrator.jacg.common.DC;
import com.adrninistrator.jacg.common.JACGCommonNameConstants;
import com.adrninistrator.jacg.common.enums.DbTableInfoEnum;
import com.adrninistrator.jacg.common.enums.SqlKeyEnum;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.dboper.DbOperWrapper;
import com.adrninistrator.jacg.dto.annotation.AnnotationAttributeInfo;
import com.adrninistrator.jacg.dto.annotation.AnnotationWithAttributeInfo;
import com.adrninistrator.jacg.dto.annotation.BaseAnnotationAttribute;
import com.adrninistrator.jacg.dto.annotation.ListStringAnnotationAttribute;
import com.adrninistrator.jacg.dto.annotation.OuterClassWithAnnotation;
import com.adrninistrator.jacg.dto.annotation.StringAnnotationAttribute;
import com.adrninistrator.jacg.dto.annotation.SuperClassWithAnnotation;
import com.adrninistrator.jacg.dto.method.FullMethodWithReturnType;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4ClassAnnotation;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4FieldAnnotation;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4MethodAnnotation;
import com.adrninistrator.jacg.extractor.common.enums.SpTxPropagationEnum;
import com.adrninistrator.jacg.handler.base.BaseHandler;
import com.adrninistrator.jacg.handler.classes.ClassInfoHandler;
import com.adrninistrator.jacg.handler.extendsimpl.JACGExtendsImplHandler;
import com.adrninistrator.jacg.util.JACGClassMethodUtil;
import com.adrninistrator.jacg.util.JACGSqlUtil;
import com.adrninistrator.javacg2.common.JavaCG2Constants;
import com.adrninistrator.javacg2.util.JavaCG2Util;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;

/**
 * @author adrninistrator
 * @date 2023/1/6
 * @description: 注解相关的查询处理类
 */
public class AnnotationHandler extends BaseHandler {
    private static final Logger logger = LoggerFactory.getLogger(AnnotationHandler.class);

    // 按方法HASH缓存已查询的方法注解信息（含空结果，生成方法完整调用链时同一方法的注解会被每行重复查询）
    // 缓存的Map仅被只读使用（遍历与get），可跨线程共享
    private final Map<String, Map<String, Map<String, BaseAnnotationAttribute>>> annotationMap4MethodCache = new ConcurrentHashMap<>();

    public static final String ANNOTATION_ATTRIBUTE_COLUMNS = JACGSqlUtil.joinColumns(DC.COMMON_ANNOTATION_ATTRIBUTE_NAME, DC.COMMON_ANNOTATION_ATTRIBUTE_TYPE,
            DC.COMMON_ANNOTATION_ATTRIBUTE_VALUE);

    private final JACGExtendsImplHandler jacgExtendsImplHandler;
    private final ClassInfoHandler classInfoHandler;

    public AnnotationHandler(ConfigureWrapper configureWrapper) {
        super(configureWrapper);
        jacgExtendsImplHandler = new JACGExtendsImplHandler(dbOperWrapper);
        classInfoHandler = new ClassInfoHandler(dbOperWrapper);
    }

    public AnnotationHandler(DbOperWrapper dbOperWrapper) {
        super(dbOperWrapper);
        jacgExtendsImplHandler = new JACGExtendsImplHandler(dbOperWrapper);
        classInfoHandler = new ClassInfoHandler(dbOperWrapper);
    }

    /**
     * 查询带有指定注解的类名列表
     *
     * @param querySimpleClassName true: 查询唯一类名 false: 查询完整类名
     * @param annotationClassName  注解类名
     * @return
     */
    public List<String> queryClassesWithAnnotation(boolean querySimpleClassName, String annotationClassName) {
        SqlKeyEnum sqlKeyEnum = querySimpleClassName ? SqlKeyEnum.CA_QUERY_SIMPLE_CLASS_NAME_WITH_ANNOTATION : SqlKeyEnum.CA_QUERY_CLASS_NAME_WITH_ANNOTATION;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select distinct " + (querySimpleClassName ? DC.CA_SIMPLE_CLASS_NAME : DC.CA_CLASS_NAME) +
                    " from " + DbTableInfoEnum.DTIE_CLASS_ANNOTATION.getTableName() +
                    " where " + DC.CA_ANNOTATION_NAME + " = ?";
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }
        return dbOperator.queryListOneColumn(sql, String.class, annotationClassName);
    }

    /**
     * 查询带有指定注解的完整方法与返回类型列表
     *
     * @param annotationClassName 指定的注解类名
     * @return
     */
    public List<FullMethodWithReturnType> queryMethodsWithAnnotation(String annotationClassName) {
        List<WriteDbData4MethodAnnotation> list = queryMethodsAndHashWithAnnotation(annotationClassName);
        if (list == null) {
            return null;
        }

        List<FullMethodWithReturnType> methodList = new ArrayList<>(list.size());
        for (WriteDbData4MethodAnnotation methodAnnotation : list) {
            methodList.add(new FullMethodWithReturnType(methodAnnotation.getFullMethod(), methodAnnotation.getReturnType()));
        }
        return methodList;
    }

    /**
     * 查询带有指定注解的方法HASH+长度列表
     *
     * @param annotationClassName 指定的注解类名
     * @return
     */
    public List<String> queryMethodHashWithAnnotation(String annotationClassName) {
        List<WriteDbData4MethodAnnotation> list = queryMethodsAndHashWithAnnotation(annotationClassName);
        if (list == null) {
            return null;
        }

        List<String> stringList = new ArrayList<>(list.size());
        for (WriteDbData4MethodAnnotation methodAnnotation : list) {
            stringList.add(methodAnnotation.getMethodHash());
        }
        return stringList;
    }

    /**
     * 从方法注解表，查询带有指定注解的完整方法及方法HASH，结果会去重
     *
     * @param annotationClassName 注解类名
     * @return
     */
    public List<WriteDbData4MethodAnnotation> queryMethodsAndHashWithAnnotation(String annotationClassName) {
        SqlKeyEnum sqlKeyEnum = SqlKeyEnum.MA_QUERY_FMAH_WITH_ANNOTATIONS;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select distinct " + JACGSqlUtil.joinColumns(DC.MA_FULL_METHOD, DC.MA_RETURN_TYPE, DC.MA_METHOD_HASH) +
                    " from " + DbTableInfoEnum.DTIE_METHOD_ANNOTATION.getTableName() +
                    " where " + DC.MA_ANNOTATION_NAME + " = ?";
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }
        return dbOperator.queryList(sql, WriteDbData4MethodAnnotation.class, annotationClassName);
    }

    /**
     * 根据完整方法，查询方法指定注解的指定属性
     *
     * @param fullMethod     完整方法
     * @param returnType     方法返回类型
     * @param annotationName 注解类名
     * @param attributeName  注解属性名
     * @param attributeName  注解属性名
     * @return attributeClassType 预期的注解属性类型
     */
    @SuppressWarnings("unchecked")
    public <T extends BaseAnnotationAttribute> T queryAttribute4MethodAnnotation(String fullMethod,
                                                                                 String returnType,
                                                                                 String annotationName,
                                                                                 String attributeName,
                                                                                 Class<T> attributeClassType) {
        String methodHash = JACGClassMethodUtil.genMethodHashWithLen(fullMethod, returnType);
        logger.debug("查询方法指定注解的指定属性 {} {} {} {} {}", fullMethod, returnType, methodHash, annotationName, attributeName);

        SqlKeyEnum sqlKeyEnum = SqlKeyEnum.MA_QUERY_SINGLE_ATTRIBUTE_BY_METHOD_HASH;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select " + JACGSqlUtil.joinColumns(DC.MA_ATTRIBUTE_TYPE, DC.MA_ATTRIBUTE_VALUE) +
                    " from " + DbTableInfoEnum.DTIE_METHOD_ANNOTATION.getTableName() +
                    " where " + DC.MA_METHOD_HASH + " = ?" +
                    " and " + DC.MA_ANNOTATION_NAME + " = ?" +
                    " and " + DC.MA_ATTRIBUTE_NAME + " = ?" +
                    " limit 1";
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }

        AnnotationAttributeInfo annotationAttributeInfo = dbOperator.queryObject(sql, AnnotationAttributeInfo.class, methodHash, annotationName, attributeName);
        if (annotationAttributeInfo == null) {
            return null;
        }

        // 根据查询的结果获取对应的注解属性值
        BaseAnnotationAttribute attribute = AnnotationAttributesParseUtil.genAnnotationAttribute(annotationAttributeInfo);
        if (!attributeClassType.isAssignableFrom(attribute.getClass())) {
            logger.error("方法注解属性的实现类型与预期不一致 {} {} {} {} {}", fullMethod, annotationName, attributeName, attribute.getClass().getName(), attributeClassType.getName());
            return null;
        }
        return (T) attribute;
    }

    /**
     * 根据完整方法，及注解类名获取对应的方法的注解信息
     *
     * @param fullMethod
     * @param returnType
     * @param annotationName
     * @return key：注解属性名称，value：注解属性
     */
    public Map<String, BaseAnnotationAttribute> queryMethodAnnotationAttributes(String fullMethod, String returnType, String annotationName) {
        String methodHash = JACGClassMethodUtil.genMethodHashWithLen(fullMethod, returnType);
        return queryMethodAnnotationAttributes(fullMethod, returnType, methodHash, annotationName);
    }

    /**
     * 根据完整方法，及注解类名获取对应的方法的注解信息
     *
     * @param fullMethod     仅用于打印日志
     * @param returnType     仅用于打印日志
     * @param methodHash
     * @param annotationName
     * @return key：注解属性名称，value：注解属性
     */
    public Map<String, BaseAnnotationAttribute> queryMethodAnnotationAttributes(String fullMethod, String returnType, String methodHash, String annotationName) {
        logger.debug("查询方法上注解的属性 {} {} {}", fullMethod, returnType, annotationName);
        String sql;
        SqlKeyEnum sqlKeyEnum = SqlKeyEnum.MA_QUERY_ALL_ATTRIBUTES;
        sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select " + ANNOTATION_ATTRIBUTE_COLUMNS +
                    " from " + DbTableInfoEnum.DTIE_METHOD_ANNOTATION.getTableName() +
                    " where " + DC.MA_METHOD_HASH + " = ?" +
                    " and " + DC.MA_ANNOTATION_NAME + " = ?";
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }

        List<AnnotationAttributeInfo> list = dbOperator.queryList(sql, AnnotationAttributeInfo.class, methodHash, annotationName);
        // 将查询到的注解属性列表转换为对应的Map
        return genAnnotationAttributeMap(list);
    }

    /**
     * 查询Spring事务注解@Transactional对应的事务传播行为，仅当确认对应方法上有@Transactional注解时，才能使用当前方法查询
     *
     * @param fullMethod
     * @param returnType
     * @return
     */
    public String querySpringTxAnnotationPropagation(String fullMethod, String returnType) {
        StringAnnotationAttribute propagationAttribute = queryAttribute4MethodAnnotation(fullMethod,
                returnType,
                JACGCommonNameConstants.SPRING_TX_ANNOTATION,
                JACGCommonNameConstants.SPRING_TX_ATTRIBUTE_PROPAGATION,
                StringAnnotationAttribute.class);
        if (propagationAttribute == null) {
            return SpTxPropagationEnum.STPE_DEFAULT_REQUIRED.getPropagation();
        }
        return propagationAttribute.getAttributeString();
    }

    /**
     * 查询指定的类（含其外部类）上@ConditionalOnClass注解的属性值，拼接为字符串
     * （从 BaseCompatibilityCheckHandler 移入的公用守护判定逻辑，供兼容性分析与取证查询复用）
     *
     * @param className 完整类名
     * @return 注解属性值拼接的字符串（逗号分隔），无注解时返回空字符串
     */
    public String queryConditionalOnClassValueStr(String className) {
        List<String> valueList = queryConditionalOnClassValueList(className);
        if (JavaCG2Util.isCollectionEmpty(valueList)) {
            return "";
        }
        return StringUtils.join(valueList, JavaCG2Constants.FLAG_COMMA);
    }

    /**
     * 查询指定的类（含其外部类）上@ConditionalOnClass注解的属性值列表
     *
     * @param className 完整类名
     * @return 注解属性值列表
     */
    public List<String> queryConditionalOnClassValueList(String className) {
        List<String> valueList = new ArrayList<>();
        // 查询指定类上的注解
        Map<String, BaseAnnotationAttribute> currentAnnotationAttributeMap = queryAnnotationAttributes4Class(className,
                JACGCommonNameConstants.SPRING_BOOT_CONDITIONAL_ON_CLASS);
        handleConditionalOnClassValue(valueList, currentAnnotationAttributeMap);

        // 查询指定类的外部类上的注解
        List<OuterClassWithAnnotation> annotationAttributeList = queryOuterClassesInfo(className, JACGCommonNameConstants.SPRING_BOOT_CONDITIONAL_ON_CLASS);
        for (OuterClassWithAnnotation outerClassWithAnnotation : annotationAttributeList) {
            handleConditionalOnClassValue(valueList, outerClassWithAnnotation.getAnnotationAttributeMap());
        }
        return valueList;
    }

    private void handleConditionalOnClassValue(List<String> valueList, Map<String, BaseAnnotationAttribute> annotationAttributeMap) {
        if (annotationAttributeMap == null) {
            return;
        }
        BaseAnnotationAttribute annotationAttributeValue = annotationAttributeMap.get(JACGCommonNameConstants.ANNOTATION_ATTRIBUTE_NAME_VALUE);
        if (annotationAttributeValue instanceof ListStringAnnotationAttribute) {
            ListStringAnnotationAttribute listStringAnnotationAttributeValue = (ListStringAnnotationAttribute) annotationAttributeValue;
            valueList.addAll(listStringAnnotationAttributeValue.getAttributeList());
        }
        BaseAnnotationAttribute annotationAttributeName = annotationAttributeMap.get(JACGCommonNameConstants.ANNOTATION_ATTRIBUTE_NAME_NAME);
        if (annotationAttributeName instanceof ListStringAnnotationAttribute) {
            ListStringAnnotationAttribute listStringAnnotationAttributeName = (ListStringAnnotationAttribute) annotationAttributeName;
            valueList.addAll(listStringAnnotationAttributeName.getAttributeList());
        }
    }

    /**
     * 根据完整类名获取对应的注解信息，Map格式
     *
     * @param className 完整类名
     * @return
     */
    public Map<String, Map<String, BaseAnnotationAttribute>> queryAnnotationMap4Class(String className) {
        /*
            返回的Map格式
                key     注解类名
                value   Map<String, BaseAnnotationAttribute> key：注解属性名称，value：注解属性
         */
        String simpleClassName = dbOperWrapper.querySimpleClassName(className);
        logger.debug("根据完整类名获取对应的注解信息 {}", simpleClassName);

        SqlKeyEnum sqlKeyEnum = SqlKeyEnum.CA_QUERY_ANNOTATIONS_BY_SIMPLE_CLASS_NAME;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select " + JACGSqlUtil.joinColumns(DC.CA_ANNOTATION_NAME, DC.CA_ATTRIBUTE_NAME, DC.CA_ATTRIBUTE_TYPE, DC.CA_ATTRIBUTE_VALUE) +
                    " from " + DbTableInfoEnum.DTIE_CLASS_ANNOTATION.getTableName() +
                    " where " + DC.CA_SIMPLE_CLASS_NAME + " = ?";
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }

        List<AnnotationWithAttributeInfo> annotationList = dbOperator.queryList(sql, AnnotationWithAttributeInfo.class, simpleClassName);
        // 根据从数据库的查询结果生成注解对应的Map信息
        return genAnnotationMapFromQueryResult(annotationList);
    }

    /**
     * 获取指定类上指定注解对应的注解属性
     *
     * @param className      完整类名
     * @param annotationName 注解类名
     * @return 若返回map isEmpty()为true，代表类上没有对应的注解。若返回map isEmpty()为false，代表代表类上有对应的注解，key：注解属性名称，value：注解属性
     */
    public Map<String, BaseAnnotationAttribute> queryAnnotationAttributes4Class(String className, String annotationName) {
        String simpleClassName = dbOperWrapper.querySimpleClassName(className);
        logger.debug("获取指定类上指定注解对应的注解属性 {}", simpleClassName);

        SqlKeyEnum sqlKeyEnum = SqlKeyEnum.CA_QUERY_ONE_ANNOTATION_BY_SIMPLE_CLASS_NAME;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select " + ANNOTATION_ATTRIBUTE_COLUMNS +
                    " from " + DbTableInfoEnum.DTIE_CLASS_ANNOTATION.getTableName() +
                    " where " + DC.CA_SIMPLE_CLASS_NAME + " = ?" +
                    " and " + DC.CA_ANNOTATION_NAME + " = ?";
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }

        List<AnnotationAttributeInfo> list = dbOperator.queryList(sql, AnnotationAttributeInfo.class, simpleClassName, annotationName);
        // 将查询到的注解属性列表转换为对应的Map
        return genAnnotationAttributeMap(list);
    }

    // 根据从数据库的查询结果生成注解对应的Map信息
    private Map<String, Map<String, BaseAnnotationAttribute>> genAnnotationMapFromQueryResult(List<AnnotationWithAttributeInfo> list) {
        if (JavaCG2Util.isCollectionEmpty(list)) {
            return Collections.emptyMap();
        }
        Map<String, Map<String, BaseAnnotationAttribute>> resultMap = new HashMap<>();
        for (AnnotationWithAttributeInfo annotationWithAttributeInfo : list) {
            // 根据查询的结果获取对应的注解属性值
            BaseAnnotationAttribute annotationAttribute = AnnotationAttributesParseUtil.genAnnotationAttribute(annotationWithAttributeInfo);
            Map<String, BaseAnnotationAttribute> attributeMap = resultMap.computeIfAbsent(annotationWithAttributeInfo.getAnnotationName(), k -> new HashMap<>());
            attributeMap.put(annotationWithAttributeInfo.getAttributeName(), annotationAttribute);
        }
        return resultMap;
    }

    /**
     * 根据完整方法与返回类型获取对应的方法的注解信息，Map格式
     * 生成方法完整调用链时每行输出都会调用本方法，且同一方法的注解信息不变，这里使用缓存避免重复查询数据库
     *
     * @param fullMethod 完整方法
     * @param returnType 方法返回类型
     * @return
     */
    public Map<String, Map<String, BaseAnnotationAttribute>> queryAnnotationMap4MethodWithReturnType(String fullMethod, String returnType) {
        /*
            返回的Map格式
                key     注解类名
                value   Map<String, BaseAnnotationAttribute> key：注解属性名称，value：注解属性
         */
        String methodHash = JACGClassMethodUtil.genMethodHashWithLen(fullMethod, returnType);
        // 优先从缓存获取（含"已查询且无注解"的空结果标记，避免对无注解方法重复查询）
        Map<String, Map<String, BaseAnnotationAttribute>> cachedAnnotationMap = annotationMap4MethodCache.get(methodHash);
        if (cachedAnnotationMap != null) {
            return cachedAnnotationMap;
        }
        logger.debug("从数据库查询方法注解信息 {} {} {}", fullMethod, returnType, methodHash);
        // 查询有方法的注解信息
        SqlKeyEnum sqlKeyEnum = SqlKeyEnum.MA_QUERY_ANNOTATION_BY_METHOD_HASH;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select " + JACGSqlUtil.joinColumns(DC.MA_METHOD_HASH, DC.MA_ANNOTATION_NAME, DC.MA_ATTRIBUTE_NAME, DC.MA_ATTRIBUTE_TYPE, DC.MA_ATTRIBUTE_VALUE) +
                    " from " + DbTableInfoEnum.DTIE_METHOD_ANNOTATION.getTableName() +
                    " where " + DC.MA_METHOD_HASH + " = ?";
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }
        List<AnnotationWithAttributeInfo> annotationList = dbOperator.queryList(sql, AnnotationWithAttributeInfo.class, methodHash);
        // 根据从数据库的查询结果生成注解对应的Map信息
        Map<String, Map<String, BaseAnnotationAttribute>> annotationMap = genAnnotationMapFromQueryResult(annotationList);
        // 查询结果写入缓存（返回的Map为只读使用，可跨线程共享；空结果同样缓存，避免重复查询）
        annotationMap4MethodCache.put(methodHash, annotationMap);
        return annotationMap;
    }

    /**
     * 查询指定类的所有父类上指定的注解属性
     *
     * @param className      指定类名
     * @param annotationName 指定的注解类名
     * @return
     */
    public List<SuperClassWithAnnotation> querySuperClassesInfo(String className, String annotationName) {
        List<SuperClassWithAnnotation> superClassWithAnnotationList = new ArrayList<>();
        String currentClassName = className;
        while (true) {
            // 查询当前类的父类名称
            String superClassName = jacgExtendsImplHandler.querySuperClassNameByFull(currentClassName);
            if (superClassName == null) {
                break;
            }
            // 获取指定类上指定注解对应的注解属性
            Map<String, BaseAnnotationAttribute> annotationAttributeMap = queryAnnotationAttributes4Class(superClassName, annotationName);
            SuperClassWithAnnotation superClassWithAnnotation = new SuperClassWithAnnotation(superClassName, annotationAttributeMap);
            superClassWithAnnotationList.add(superClassWithAnnotation);
            // 继续查询当前父类的父类
            currentClassName = superClassName;
        }
        return superClassWithAnnotationList;
    }

    /**
     * 查询指定类的所有外部类上指定的注解属性
     *
     * @param className      指定类名
     * @param annotationName 指定的注解类名
     * @return
     */
    public List<OuterClassWithAnnotation> queryOuterClassesInfo(String className, String annotationName) {
        List<OuterClassWithAnnotation> outerClassWithAnnotationList = new ArrayList<>();
        String currentClassName = className;
        while (true) {
            // 查询当前类的外部类名称
            String outerClassName = classInfoHandler.queryOuterClass(currentClassName);
            if (outerClassName == null) {
                break;
            }
            // 获取指定类上指定注解对应的注解属性
            Map<String, BaseAnnotationAttribute> annotationAttributeMap = queryAnnotationAttributes4Class(outerClassName, annotationName);
            OuterClassWithAnnotation outerClassWithAnnotation = new OuterClassWithAnnotation(outerClassName, annotationAttributeMap);
            outerClassWithAnnotationList.add(outerClassWithAnnotation);
            // 继续查询当前外部类的外部类
            currentClassName = outerClassName;
        }
        return outerClassWithAnnotationList;
    }

    /**
     * 查询在字段上有指定注解的字段及对应的类信息
     *
     * @param annotationClassName
     * @return
     */
    public List<WriteDbData4FieldAnnotation> queryClassFieldsWithAnnotation(String annotationClassName) {
        SqlKeyEnum sqlKeyEnum = SqlKeyEnum.FA_QUERY_CLASS_FIELD_WITH_ANNOTATIONS;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select distinct " + JACGSqlUtil.joinColumns(DC.FA_SIMPLE_CLASS_NAME, DC.FA_FIELD_NAME, DC.FA_CLASS_NAME) +
                    " from " + DbTableInfoEnum.DTIE_FIELD_ANNOTATION.getTableName() +
                    " where " + DC.FA_ANNOTATION_NAME + " = ?";
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }
        return dbOperator.queryList(sql, WriteDbData4FieldAnnotation.class, annotationClassName);
    }

    /**
     * 获取指定字段上指定注解对应的注解属性
     *
     * @param className      完整类名
     * @param fieldName      字段名称
     * @param annotationName 注解类名
     * @return 若返回map isEmpty()为true，代表类上没有对应的注解。若返回map isEmpty()为false，代表代表类上有对应的注解，key：注解属性名称，value：注解属性
     */
    public Map<String, BaseAnnotationAttribute> queryAnnotationAttributes4Field(String className, String fieldName, String annotationName) {
        String simpleClassName = dbOperWrapper.querySimpleClassName(className);
        logger.debug("获取指定字段上指定注解对应的注解属性 {} {}", simpleClassName, fieldName);
        SqlKeyEnum sqlKeyEnum = SqlKeyEnum.FA_QUERY_ONE_ANNOTATION_BY_CLASS_FIELD;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select " + ANNOTATION_ATTRIBUTE_COLUMNS +
                    " from " + DbTableInfoEnum.DTIE_FIELD_ANNOTATION.getTableName() +
                    " where " + DC.FA_SIMPLE_CLASS_NAME + " = ?" +
                    " and " + DC.FA_FIELD_NAME + " = ?" +
                    " and " + DC.FA_ANNOTATION_NAME + " = ?";
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }
        List<AnnotationAttributeInfo> list = dbOperator.queryList(sql, AnnotationAttributeInfo.class, simpleClassName, fieldName, annotationName);
        // 将查询到的注解属性列表转换为对应的Map
        return genAnnotationAttributeMap(list);
    }

    /**
     * 根据指定的注解及属性，查询对应的类的注解信息
     *
     * @param annotationName 注解名称
     * @param attributeName  注解属性名称
     * @param attributeValue 注解属性值
     * @return
     */
    public List<WriteDbData4ClassAnnotation> queryClassAnnotationByAnnotationAttribute(String annotationName, String attributeName, String attributeValue) {
        SqlKeyEnum sqlKeyEnum = SqlKeyEnum.CA_QUERY_ONE_ANNOTATION_BY_ANNOTATION_ATTRIBUTE;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select " + JACGSqlUtil.getTableAllColumns(DbTableInfoEnum.DTIE_CLASS_ANNOTATION) +
                    " from " + DbTableInfoEnum.DTIE_CLASS_ANNOTATION.getTableName() +
                    " where " + DC.CA_ANNOTATION_NAME + " = ?" +
                    " and " + DC.CA_ATTRIBUTE_NAME + " = ?" +
                    " and " + DC.CA_ATTRIBUTE_VALUE + " = ?";
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }
        return dbOperator.queryList(sql, WriteDbData4ClassAnnotation.class, annotationName, attributeName, attributeValue);
    }

    /**
     * 将查询到的注解属性列表转换为对应的Map
     *
     * @param list
     * @return
     */
    private Map<String, BaseAnnotationAttribute> genAnnotationAttributeMap(List<AnnotationAttributeInfo> list) {
        if (JavaCG2Util.isCollectionEmpty(list)) {
            return Collections.emptyMap();
        }

        Map<String, BaseAnnotationAttribute> annotationAttributeMap = new HashMap<>(list.size());
        for (AnnotationAttributeInfo annotationAttributeInfo : list) {
            // 根据查询的结果获取对应的注解属性值
            annotationAttributeMap.put(annotationAttributeInfo.getAttributeName(), AnnotationAttributesParseUtil.genAnnotationAttribute(annotationAttributeInfo));
        }
        return annotationAttributeMap;
    }

    /**
     * 获取字段上的@JsonProperty注解的value属性值
     *
     * @param className 类名
     * @param fieldName 字段名
     * @return
     */
    public String queryFieldJsonPropertyValue(String className, String fieldName) {
        Map<String, BaseAnnotationAttribute> fieldAnnotationAttributeMap = queryAnnotationAttributes4Field(className, fieldName,
                JACGCommonNameConstants.JSON_PROPERTY_ANNOTATION_NAME_);
        String jsonPropertyValue = AnnotationAttributesParseUtil.getAttributeStringValue(fieldAnnotationAttributeMap, JACGCommonNameConstants.ANNOTATION_ATTRIBUTE_NAME_VALUE);
        // @JsonProperty注解属性值若为""，也当作null
        return StringUtils.isBlank(jsonPropertyValue) ? null : jsonPropertyValue;
    }

    /**
     * 根据完整方法，查询方法指定参数的注解的指定属性
     *
     * @param fullMethod     完整方法
     * @param returnType     方法返回类型
     * @param argSeq         参数序号，从0开始
     * @param annotationName 注解类名
     * @param attributeName  注解属性名
     * @param attributeName  注解属性名
     * @return attributeClassType 预期的注解属性类型
     */
    @SuppressWarnings("unchecked")
    public <T extends BaseAnnotationAttribute> T queryAttribute4MethodArgAnnotation(String fullMethod,
                                                                                    String returnType,
                                                                                    int argSeq,
                                                                                    String annotationName,
                                                                                    String attributeName,
                                                                                    Class<T> attributeClassType) {
        String methodHash = JACGClassMethodUtil.genMethodHashWithLen(fullMethod, returnType);
        logger.debug("查询方法指定参数的指定注解的指定属性 {} {} {} {} {} {}", fullMethod, returnType, argSeq, methodHash, annotationName, attributeName);

        SqlKeyEnum sqlKeyEnum = SqlKeyEnum.MAA_QUERY_SINGLE_ATTRIBUTE_BY_METHOD_HASH;
        String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
        if (sql == null) {
            sql = "select " + JACGSqlUtil.joinColumns(DC.MA_ATTRIBUTE_TYPE, DC.MA_ATTRIBUTE_VALUE) +
                    " from " + DbTableInfoEnum.DTIE_METHOD_ARG_ANNOTATION.getTableName() +
                    " where " + DC.MAA_METHOD_HASH + " = ?" +
                    " and " + DC.MAA_ARG_SEQ + " = ?" +
                    " and " + DC.MAA_ANNOTATION_NAME + " = ?" +
                    " and " + DC.MAA_ATTRIBUTE_NAME + " = ?" +
                    " limit 1";
            sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
        }

        AnnotationAttributeInfo annotationAttributeInfo = dbOperator.queryObject(sql, AnnotationAttributeInfo.class, methodHash, argSeq, annotationName, attributeName);
        if (annotationAttributeInfo == null) {
            return null;
        }

        // 根据查询的结果获取对应的注解属性值
        BaseAnnotationAttribute attribute = AnnotationAttributesParseUtil.genAnnotationAttribute(annotationAttributeInfo);
        if (!attributeClassType.isAssignableFrom(attribute.getClass())) {
            logger.error("方法注解属性的实现类型与预期不一致 {} {} {} {} {} {}", fullMethod, argSeq, annotationName, attributeName, attribute.getClass().getName(), attributeClassType.getName());
            return null;
        }
        return (T) attribute;
    }
}