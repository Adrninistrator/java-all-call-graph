package com.adrninistrator.jacg.compatibility.handler;

import com.adrninistrator.jacg.common.DC;
import com.adrninistrator.jacg.common.enums.DbTableInfoEnum;
import com.adrninistrator.jacg.common.enums.SqlKeyEnum;
import com.adrninistrator.jacg.compatibility.FrameworkEntryAnnotationEnum;
import com.adrninistrator.jacg.compatibility.JarKindEnum;
import com.adrninistrator.jacg.compatibility.ProjectClassExpression;
import com.adrninistrator.jacg.compatibility.ProjectClassJudge;
import com.adrninistrator.jacg.dboper.DbOperWrapper;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4ClassInfo;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4JarInfo;
import com.adrninistrator.jacg.handler.classes.ClassInfoHandler;
import com.adrninistrator.jacg.util.JACGSqlUtil;
import com.adrninistrator.javacg2.util.JavaCG2Util;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * 基于 focused 小库（H2）的可达性数据源（2026-11-07）
 * 从原 FocusedReachabilityAnalyzer 中抽出，行为与查询 SQL 保持不变；供人工深挖/SQL 查证场景使用。
 *
 * @author adrninistrator
 * @date 2026/11/7
 */
public class DbReachabilityDataProvider implements ReachabilityDataProvider {
    private static final Logger logger = LoggerFactory.getLogger(DbReachabilityDataProvider.class);

    // 批量 IN 查询的每批数量
    private static final int QUERY_BATCH_SIZE = 500;

    private final DbOperWrapper focusedDbOperWrapper;
    private final ClassInfoHandler classInfoHandler;

    // 小库 jar 信息缓存：jar_num → jar 信息
    private final Map<Integer, WriteDbData4JarInfo> focusedJarInfoMap;

    // 项目类范围表达式（为空时使用内置结构识别）
    private ProjectClassExpression projectClassExpression;

    // 方法调用方查询缓存：key: 方法 full_method，value: 调用方 full_method 列表
    private final Map<String, List<String>> callerCache;

    public DbReachabilityDataProvider(DbOperWrapper focusedDbOperWrapper) {
        this.focusedDbOperWrapper = focusedDbOperWrapper;
        this.classInfoHandler = new ClassInfoHandler(focusedDbOperWrapper);
        this.focusedJarInfoMap = new HashMap<>(64);
        this.callerCache = new HashMap<>(1024);
        initFocusedJarKindMap();
    }

    public DbReachabilityDataProvider setProjectClassExpression(ProjectClassExpression projectClassExpression) {
        this.projectClassExpression = projectClassExpression;
        return this;
    }

    // 初始化小库 jar 归属缓存（jar_info 全表一次加载）
    private void initFocusedJarKindMap() {
        try {
            String sql = "select " + JACGSqlUtil.getTableAllColumns(DbTableInfoEnum.DTIE_JAR_INFO) +
                    " from " + DbTableInfoEnum.DTIE_JAR_INFO.getTableName("", "");
            List<WriteDbData4JarInfo> jarInfoList = focusedDbOperWrapper.getDbOperator().queryList(sql, WriteDbData4JarInfo.class);
            if (JavaCG2Util.isCollectionEmpty(jarInfoList)) {
                return;
            }
            for (WriteDbData4JarInfo jarInfo : jarInfoList) {
                focusedJarInfoMap.put(jarInfo.getJarNum(), jarInfo);
            }
            logger.info("小库jar信息缓存初始化完毕 jar数 {}", focusedJarInfoMap.size());
        } catch (Exception e) {
            logger.warn("小库jar归属缓存初始化失败，应用入口判定将不可用 {}", e.getMessage());
        }
    }

    @Override
    public List<Map<String, String>> queryUsagePoints(Map<String, String> missingSimpleToFullMap) {
        List<Map<String, String>> usagePointList = new ArrayList<>();
        List<String> simpleClassNameList = new ArrayList<>(missingSimpleToFullMap.keySet());
        for (int i = 0; i < simpleClassNameList.size(); i += QUERY_BATCH_SIZE) {
            List<String> batchList = simpleClassNameList.subList(i, Math.min(i + QUERY_BATCH_SIZE, simpleClassNameList.size()));
            String pairSql = focusedDbOperWrapper.getCachedSql(SqlKeyEnum.FRA_QUERY_USAGE_POINTS_PAIR, batchList.size());
            if (pairSql == null) {
                pairSql = "select concat(" + DC.MC_CALLEE_FULL_METHOD + ", chr(9), " + DC.MC_CALLER_FULL_METHOD + ")" +
                        " from " + DbTableInfoEnum.DTIE_METHOD_CALL.getTableName("", "") +
                        " where " + DC.MC_CALLEE_SIMPLE_CLASS_NAME + " in " + JACGSqlUtil.genQuestionString(batchList.size());
                pairSql = focusedDbOperWrapper.cacheSql(SqlKeyEnum.FRA_QUERY_USAGE_POINTS_PAIR, pairSql, batchList.size());
            }
            List<String> pairList = focusedDbOperWrapper.getDbOperator().queryListOneColumn(pairSql, String.class, batchList.toArray());
            if (JavaCG2Util.isCollectionEmpty(pairList)) {
                continue;
            }
            // 按缺失类完整类名前缀过滤（同名类去歧义）
            for (String pair : pairList) {
                String calleeFullMethod = StringUtils.substringBefore(pair, "\t");
                String callerFullMethod = StringUtils.substringAfter(pair, "\t");
                for (Map.Entry<String, String> missingEntry : missingSimpleToFullMap.entrySet()) {
                    if (calleeFullMethod.startsWith(missingEntry.getValue() + ":")) {
                        Map<String, String> usagePoint = new HashMap<>(2);
                        usagePoint.put("callee", calleeFullMethod);
                        usagePoint.put("caller", callerFullMethod);
                        usagePointList.add(usagePoint);
                        break;
                    }
                }
            }
        }
        logger.info("查到缺失类使用点 {} 个（缺失类 {} 个）", usagePointList.size(), missingSimpleToFullMap.size());
        return usagePointList;
    }

    @Override
    public List<String> queryMethodsByAnnotation(Set<String> annotationNameSet) {
        List<String> resultList = new ArrayList<>();
        if (JavaCG2Util.isCollectionEmpty(annotationNameSet)) {
            return resultList;
        }
        List<String> annotationNameList = new ArrayList<>(annotationNameSet);
        for (int start = 0; start < annotationNameList.size(); start += QUERY_BATCH_SIZE) {
            int end = Math.min(start + QUERY_BATCH_SIZE, annotationNameList.size());
            List<String> batchList = annotationNameList.subList(start, end);
            String placeholders = String.join(",", Collections.nCopies(batchList.size(), "?"));
            String sql = focusedDbOperWrapper.getCachedSql(SqlKeyEnum.FRA_QUERY_METHODS_BY_ANNOTATION);
            if (sql == null) {
                sql = "select concat(" + DC.MA_FULL_METHOD + ", chr(9), " + DC.MA_ANNOTATION_NAME + ")" +
                        " from " + DbTableInfoEnum.DTIE_METHOD_ANNOTATION.getTableName("", "") +
                        " where " + DC.MA_ANNOTATION_NAME + " in (" + placeholders + ")";
                sql = focusedDbOperWrapper.cacheSql(SqlKeyEnum.FRA_QUERY_METHODS_BY_ANNOTATION, sql);
            }
            resultList.addAll(focusedDbOperWrapper.getDbOperator().queryListOneColumn(sql, String.class, batchList.toArray()));
        }
        return resultList;
    }

    @Override
    public List<String> queryEntryAnnotations(String method) {
        String className = StringUtils.substringBefore(method, ":");
        String simpleClassName = StringUtils.substringAfterLast(className, ".");
        List<String> rowList = queryMethodAnnotationPairRows(className, simpleClassName);
        List<String> matchedList = new ArrayList<>();
        if (JavaCG2Util.isCollectionEmpty(rowList)) {
            return matchedList;
        }
        for (String row : rowList) {
            String rowFullMethod = StringUtils.substringBefore(row, "\t");
            String rowAnnotationName = StringUtils.substringAfter(row, "\t");
            if (!FrameworkEntryAnnotationEnum.match(rowAnnotationName)) {
                continue;
            }
            if (method.equals(rowFullMethod)) {
                matchedList.add(rowAnnotationName);
            } else if (StringUtils.substringBefore(rowFullMethod, ":").equals(className)
                    && !matchedList.contains(rowAnnotationName)) {
                matchedList.add(rowAnnotationName + "（同类：" + StringUtils.substringAfter(rowFullMethod, ":") + "）");
            }
        }
        return matchedList;
    }

    @Override
    public String queryConditionalGuardInfo(String method) {
        String className = StringUtils.substringBefore(method, ":");
        String simpleClassName = StringUtils.substringAfterLast(className, ".");
        List<String> rowList = queryMethodAnnotationPairRows(className, simpleClassName);
        if (JavaCG2Util.isCollectionEmpty(rowList)) {
            return null;
        }
        List<String> guardList = new ArrayList<>();
        for (String row : rowList) {
            String rowFullMethod = StringUtils.substringBefore(row, "\t");
            String rowAnnotationName = StringUtils.substringAfter(row, "\t");
            if (!method.equals(rowFullMethod)) {
                continue;
            }
            if (rowAnnotationName.startsWith("org.springframework.boot.autoconfigure.condition.ConditionalOnProperty")
                    || rowAnnotationName.startsWith("org.springframework.context.annotation.Profile")) {
                guardList.add(rowAnnotationName.substring(rowAnnotationName.lastIndexOf('.') + 1));
            }
        }
        return guardList.isEmpty() ? null : StringUtils.join(guardList, "，");
    }

    @Override
    public String queryMethodJarPath(String method) {
        String className = StringUtils.substringBefore(method, ":");
        WriteDbData4ClassInfo classInfo = classInfoHandler.queryClassInfoByClassName(className);
        if (classInfo == null) {
            return null;
        }
        WriteDbData4JarInfo jarInfo = focusedJarInfoMap.get(classInfo.getJarNum());
        if (jarInfo == null) {
            return null;
        }
        JarKindEnum kind = ProjectClassJudge.judgeJarKindWithExpression(jarInfo.getJarType(),
                jarInfo.getJarFullPath(), jarInfo.getInnerJarPath(), classInfo.getClassPathInJar(),
                className, projectClassExpression);
        if (kind == JarKindEnum.APP_JAR) {
            return jarInfo.getJarFullPath();
        }
        return null;
    }

    @Override
    public List<String> queryCallers(String method) {
        List<String> cached = callerCache.get(method);
        if (cached != null) {
            return cached;
        }
        String className = StringUtils.substringBefore(method, ":");
        String simpleClassName = StringUtils.substringAfterLast(className, ".");
        String sql = focusedDbOperWrapper.getCachedSql(SqlKeyEnum.FRA_QUERY_CALLERS);
        if (sql == null) {
            sql = "select distinct " + DC.MC_CALLER_FULL_METHOD +
                    " from " + DbTableInfoEnum.DTIE_METHOD_CALL.getTableName("", "") +
                    " where " + DC.MC_CALLEE_SIMPLE_CLASS_NAME + " in (?, ?)" +
                    " and " + DC.MC_CALLEE_FULL_METHOD + " = ?";
            sql = focusedDbOperWrapper.cacheSql(SqlKeyEnum.FRA_QUERY_CALLERS, sql);
        }
        List<String> callerList = focusedDbOperWrapper.getDbOperator().queryListOneColumn(sql, String.class, simpleClassName, className, method);
        List<String> result = callerList == null ? Collections.emptyList() : callerList;
        callerCache.put(method, result);
        return result;
    }

    @Override
    public boolean classExists(String className) {
        try {
            return classInfoHandler.queryClassInfoByClassName(className) != null;
        } catch (Exception e) {
            logger.warn("查询类是否存在失败: {}", className, e);
            return false;
        }
    }

    private List<String> queryMethodAnnotationPairRows(String className, String simpleClassName) {
        String pairSql = focusedDbOperWrapper.getCachedSql(SqlKeyEnum.FRA_QUERY_METHOD_ANNOTATIONS_PAIR);
        if (pairSql == null) {
            pairSql = "select concat(" + DC.MA_FULL_METHOD + ", chr(9), " + DC.MA_ANNOTATION_NAME + ")" +
                    " from " + DbTableInfoEnum.DTIE_METHOD_ANNOTATION.getTableName("", "") +
                    " where " + DC.MA_SIMPLE_CLASS_NAME + " in (?, ?)";
            pairSql = focusedDbOperWrapper.cacheSql(SqlKeyEnum.FRA_QUERY_METHOD_ANNOTATIONS_PAIR, pairSql);
        }
        return focusedDbOperWrapper.getDbOperator().queryListOneColumn(pairSql, String.class, simpleClassName, className);
    }

    }