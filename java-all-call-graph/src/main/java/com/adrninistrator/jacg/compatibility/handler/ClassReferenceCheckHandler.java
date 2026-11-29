package com.adrninistrator.jacg.compatibility.handler;

import com.adrninistrator.jacg.common.DC;
import com.adrninistrator.jacg.common.JACGConstants;
import com.adrninistrator.jacg.common.enums.DbTableInfoEnum;
import com.adrninistrator.jacg.common.enums.SqlKeyEnum;
import com.adrninistrator.jacg.compatibility.CompatibilityPriorityEnum;
import com.adrninistrator.jacg.compatibility.CompatibilityRecordClassifier;
import com.adrninistrator.jacg.compatibility.trace.ClassUpstreamTracer;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.dto.compatibility.UpstreamTraceResult;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4ClassInfo;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4ClassReference;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4JarInfo;
import com.adrninistrator.jacg.el.manager.ElManager;
import com.adrninistrator.jacg.handler.querybypage.QueryByPageHandler;
import com.adrninistrator.jacg.handler.querybypage.callback.QueryByPageCallBack;
import com.adrninistrator.jacg.util.JACGSqlUtil;
import com.adrninistrator.jacg.writer.WriterSupportHeader;
import com.adrninistrator.javacg2.util.JavaCG2Util;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.IOException;
import java.sql.Connection;
import java.sql.PreparedStatement;
import java.sql.ResultSet;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

/**
 * @author adrninistrator
 * @date 2025/8/10
 * @description: 检查被引用的类处理类
 */
public class ClassReferenceCheckHandler extends BaseCompatibilityCheckHandler implements QueryByPageCallBack<String> {

    private static final Logger logger = LoggerFactory.getLogger(ClassReferenceCheckHandler.class);

    // 代表当前查询的唯一类名
    private String currentSimpleClassName = null;

    // 是否按 class_reference 分页批量处理
    private boolean useBatchReference;

    // 需人工核实结果文件的Writer（写有正向命中信号且依赖链非空的记录）
    private WriterSupportHeader reviewWriter;

    // 链空汇总结果文件的Writer（写有正向命中信号但依赖链为空的降级记录）
    private WriterSupportHeader emptyChainWriter;

    // 全量结果文件的Writer（写全部记录，含被过滤的）
    private WriterSupportHeader fullWriter;

    // 兼容性检查记录分类器
    private CompatibilityRecordClassifier classifier;

    // 类向上追溯器（生成项目类依赖链）
    private ClassUpstreamTracer upstreamTracer;

    private ElManager elManager;

    public ClassReferenceCheckHandler(ConfigureWrapper configureWrapper) {
        super(configureWrapper);
    }

    // 检查类中引用的类是否存在
    public boolean check() {
        if (useBatchReference) {
            return checkByBatchReference();
        }
        return QueryByPageHandler.queryAndHandle(this, 0);
    }

    public void setUseBatchReference(boolean useBatchReference) {
        this.useBatchReference = useBatchReference;
    }

    /**
     * 按 class_reference 分页批量处理：一次查询取回引用行 + 类路径，替代逐类查询
     */
    private boolean checkByBatchReference() {
        String referenceTable = JACGSqlUtil.replaceFlagInSql(DbTableInfoEnum.DTIE_CLASS_REFERENCE.getTableName(),
                dbOperWrapper.getDbOperator().getAppName(), dbOperWrapper.getDbOperator().getTableSuffix());
        String classInfoTable = JACGSqlUtil.replaceFlagInSql(DbTableInfoEnum.DTIE_CLASS_INFO.getTableName(),
                dbOperWrapper.getDbOperator().getAppName(), dbOperWrapper.getDbOperator().getTableSuffix());
        String sql = "select cr." + DC.CR_RECORD_ID + ", cr." + DC.CR_CLASS_NAME + ", cr." + DC.CR_SIMPLE_CLASS_NAME +
                ", cr." + DC.CR_REFERENCED_CLASS_NAME + ", cr." + DC.CR_JAR_NUM + ", cr." + DC.CR_REFERENCE_POSITION +
                ", ci." + DC.CI_CLASS_PATH_IN_JAR +
                " from " + referenceTable + " cr join " + classInfoTable + " ci on ci." + DC.CI_CLASS_NAME +
                " = cr." + DC.CR_CLASS_NAME +
                " where cr." + DC.CR_RECORD_ID + " > ? order by cr." + DC.CR_RECORD_ID + " limit ?";
        Map<String, String> conditionalOnClassCache = new HashMap<>();
        Map<String, UpstreamTraceResult> traceCache = new HashMap<>();
        long lastRecordId = 0;
        long startTime = System.currentTimeMillis();
        long recordNum = 0;
        try (Connection connection = dbOperWrapper.getDbOperator().getConnection()) {
            while (true) {
                List<BatchReferenceRow> rowList = new ArrayList<>();
                try (PreparedStatement ps = connection.prepareStatement(sql)) {
                    ps.setFetchSize(JACGConstants.DB_PAGE_HANDLE_SIZE);
                    ps.setLong(1, lastRecordId);
                    ps.setInt(2, JACGConstants.DB_PAGE_HANDLE_SIZE + 1);
                    try (ResultSet rs = ps.executeQuery()) {
                        while (rs.next()) {
                            BatchReferenceRow row = new BatchReferenceRow();
                            row.recordId = rs.getLong(1);
                            row.className = rs.getString(2);
                            row.simpleClassName = rs.getString(3);
                            row.referencedClassName = rs.getString(4);
                            row.jarNum = rs.getInt(5);
                            row.referencePosition = rs.getString(6);
                            row.classPathInJar = rs.getString(7);
                            rowList.add(row);
                        }
                    }
                }
                if (rowList.isEmpty()) {
                    break;
                }
                boolean lastPage = rowList.size() <= JACGConstants.DB_PAGE_HANDLE_SIZE;
                if (!lastPage) {
                    rowList = rowList.subList(0, JACGConstants.DB_PAGE_HANDLE_SIZE);
                }
                lastRecordId = rowList.get(rowList.size() - 1).recordId;
                for (BatchReferenceRow row : rowList) {
                    handleBatchReferenceRow(row, conditionalOnClassCache, traceCache);
                    recordNum++;
                }
                if (lastPage) {
                    break;
                }
            }
        } catch (Exception e) {
            logger.error("类级批量引用检查失败 ", e);
            return false;
        }
        logger.info("类级批量引用检查完成，记录数 {} 耗时 {}ms", recordNum, System.currentTimeMillis() - startTime);
        return true;
    }

    private void handleBatchReferenceRow(BatchReferenceRow row, Map<String, String> conditionalOnClassCache,
                                         Map<String, UpstreamTraceResult> traceCache) throws IOException {
        if (checkClassExists(row.referencedClassName)) {
            return;
        }
        if (elManager.checkIgnoreJCCClassReference(row.className, row.referencedClassName)) {
            return;
        }
        String conditionalOnClassValue = conditionalOnClassCache.get(row.className);
        if (conditionalOnClassValue == null) {
            conditionalOnClassValue = queryConditionalOnClassValueStr(row.className);
            conditionalOnClassCache.put(row.className, conditionalOnClassValue);
        }
        UpstreamTraceResult traceResult = traceCache.get(row.simpleClassName);
        if (traceResult == null) {
            traceResult = upstreamTracer.trace(row.simpleClassName);
            traceCache.put(row.simpleClassName, traceResult);
        }
        boolean tracedToProject = traceResult.isHit();
        CompatibilityPriorityEnum priority = classifier.classify(row.className, row.referencedClassName, tracedToProject);
        StringBuilder dependencyChain = new StringBuilder();
        if (tracedToProject) {
            dependencyChain.append(traceResult.genHitChainFullClassName()).append(">").append(row.referencedClassName);
        }
        WriteDbData4JarInfo jarInfo = jarInfoMap.get(row.jarNum);
        fullWriter.writeDataInLine(row.className,
                conditionalOnClassValue,
                row.classPathInJar,
                jarInfo.getJarFullPath(),
                jarInfo.getInnerJarPath(),
                row.referencedClassName,
                dependencyChain.toString(),
                priority.getCode(),
                row.referencePosition);
        if (priority.isNeedReview()) {
            WriterSupportHeader targetWriter = tracedToProject ? reviewWriter : emptyChainWriter;
            targetWriter.writeDataInLine(row.className,
                    conditionalOnClassValue,
                    row.classPathInJar,
                    jarInfo.getJarFullPath(),
                    jarInfo.getInnerJarPath(),
                    row.referencedClassName,
                    dependencyChain.toString(),
                    priority.getCode(),
                    row.referencePosition);
        }
    }

    private static class BatchReferenceRow {
        private long recordId;
        private String className;
        private String simpleClassName;
        private String referencedClassName;
        private int jarNum;
        private String referencePosition;
        private String classPathInJar;
    }

    @Override
    public int queryCurrentEndId(int currentStartId, Object... argsByPage) {
        // 当前方法的返回值不使用，返回任意值
        return 0;
    }

    @Override
    public List<String> queryDataByPage(int currentStartId, int currentEndId, boolean lastQuery, Object... argsByPage) {
        List<String> list;
        if (currentSimpleClassName == null) {
            // 首次查询
            SqlKeyEnum sqlKeyEnum = SqlKeyEnum.CR_QUERY_SIMPLE_CLASS_NAME_FIRST;
            String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
            if (sql == null) {
                sql = "select distinct(" + DC.CR_SIMPLE_CLASS_NAME + ")" +
                        " from " + DbTableInfoEnum.DTIE_CLASS_REFERENCE.getTableName() +
                        " order by " + DC.CR_SIMPLE_CLASS_NAME +
                        " limit ?";
                sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
            }
            list = dbOperator.queryListOneColumn(sql, String.class, JACGConstants.DB_PAGE_HANDLE_SIZE);
        } else {
            // 非首次查询
            SqlKeyEnum sqlKeyEnum = SqlKeyEnum.CR_QUERY_SIMPLE_CLASS_NAME_BY_PAGE;
            String sql = dbOperWrapper.getCachedSql(sqlKeyEnum);
            if (sql == null) {
                sql = "select distinct(" + DC.CR_SIMPLE_CLASS_NAME + ")" +
                        " from " + DbTableInfoEnum.DTIE_CLASS_REFERENCE.getTableName() +
                        " where " + DC.CR_SIMPLE_CLASS_NAME + " > ?" +
                        " order by " + DC.CR_SIMPLE_CLASS_NAME +
                        " limit ?";
                sql = dbOperWrapper.cacheSql(sqlKeyEnum, sql);
            }
            list = dbOperator.queryListOneColumn(sql, String.class, currentSimpleClassName, JACGConstants.DB_PAGE_HANDLE_SIZE);
        }

        if (!JavaCG2Util.isCollectionEmpty(list)) {
            // 查询结果非空，修改当前查询的唯一类名
            currentSimpleClassName = list.get(list.size() - 1);
        }
        return list;
    }

    @Override
    public boolean handleDataList(List<String> dataList, Object... argsByPage) throws Exception {
        for (String simpleClassName : dataList) {
            // 查询完整类名
            String className = dbOperWrapper.queryClassNameBySimple(simpleClassName);
            // 通过类名查询被引用的类名
            List<WriteDbData4ClassReference> classReferenceList = classInfoHandler.queryReferencedClassInfo(className);
            if (classReferenceList.isEmpty()) {
                continue;
            }
            // 同一引用类的信息按需查询一次（避免每条缺失引用重复查库）
            WriteDbData4ClassInfo classInfo = null;
            String conditionalOnClassValue = null;
            boolean conditionalOnClassValueComputed = false;
            UpstreamTraceResult traceResult = null;
            for (WriteDbData4ClassReference classReference : classReferenceList) {
                // 检查指定的类是否存在
                if (checkClassExists(classReference.getReferencedClassName())) {
                    continue;
                }
                // 被引用的类不存在
                if (classInfo == null) {
                    classInfo = classInfoHandler.queryClassInfoByClassName(className);
                }
                if (elManager.checkIgnoreJCCClassReference(className, classReference.getReferencedClassName())) {
                    // 忽略当前类引用关系
                    continue;
                }

                // 向上追溯直接引用方是否被项目类依赖（按引用类缓存）
                if (traceResult == null) {
                    traceResult = upstreamTracer.trace(simpleClassName);
                }
                boolean tracedToProject = traceResult.isHit();

                // 判定记录优先级（追溯命中参与判定：关注范围未命中但链非空时定为P2B）
                CompatibilityPriorityEnum priority = classifier.classify(className, classReference.getReferencedClassName(), tracedToProject);

                // 生成项目类依赖链（完整类名形式：最顶层项目类>…>直接引用方>被引用的不存在的类），未追溯到项目类时为空
                StringBuilder dependencyChain = new StringBuilder();
                if (tracedToProject) {
                    dependencyChain.append(traceResult.genHitChainFullClassName()).append(">").append(classReference.getReferencedClassName());
                }

                if (!conditionalOnClassValueComputed) {
                    conditionalOnClassValue = queryConditionalOnClassValueStr(className);
                    conditionalOnClassValueComputed = true;
                }
                WriteDbData4JarInfo jarInfo = jarInfoMap.get(classReference.getJarNum());
                // 全量文件写入全部记录；人工复核文件写"有正向命中信号且链非空"的记录；链空汇总文件写"有正向命中信号但链空"的降级记录
                fullWriter.writeDataInLine(className,
                        conditionalOnClassValue,
                        classInfo.getClassPathInJar(),
                        jarInfo.getJarFullPath(),
                        jarInfo.getInnerJarPath(),
                        classReference.getReferencedClassName(),
                        dependencyChain.toString(),
                        priority.getCode(),
                        classReference.getReferencePosition());
                if (priority.isNeedReview()) {
                    WriterSupportHeader targetWriter = tracedToProject ? reviewWriter : emptyChainWriter;
                    targetWriter.writeDataInLine(className,
                            conditionalOnClassValue,
                            classInfo.getClassPathInJar(),
                            jarInfo.getJarFullPath(),
                            jarInfo.getInnerJarPath(),
                            classReference.getReferencedClassName(),
                            dependencyChain.toString(),
                            priority.getCode(),
                            classReference.getReferencePosition());
                }
            }
        }
        return true;
    }

    // 查询结果为空时需要结束循环查询
    @Override
    public boolean exitWhenQueryEmpty() {
        return true;
    }

    public void setReviewWriter(WriterSupportHeader reviewWriter) {
        this.reviewWriter = reviewWriter;
    }

    public void setEmptyChainWriter(WriterSupportHeader emptyChainWriter) {
        this.emptyChainWriter = emptyChainWriter;
    }

    public void setFullWriter(WriterSupportHeader fullWriter) {
        this.fullWriter = fullWriter;
    }

    public void setClassifier(CompatibilityRecordClassifier classifier) {
        this.classifier = classifier;
    }

    public void setUpstreamTracer(ClassUpstreamTracer upstreamTracer) {
        this.upstreamTracer = upstreamTracer;
    }

    public void setElManager(ElManager elManager) {
        this.elManager = elManager;
    }
}
