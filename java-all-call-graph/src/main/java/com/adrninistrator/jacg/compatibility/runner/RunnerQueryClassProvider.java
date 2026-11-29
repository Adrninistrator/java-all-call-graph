package com.adrninistrator.jacg.compatibility.runner;

import com.adrninistrator.jacg.common.DC;
import com.adrninistrator.jacg.common.JACGConstants;
import com.adrninistrator.jacg.common.enums.DbTableInfoEnum;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.conf.enums.ConfigDbKeyEnum;
import com.adrninistrator.jacg.conf.enums.OtherConfigFileUseListEnum;
import com.adrninistrator.jacg.dboper.DbInitializer;
import com.adrninistrator.jacg.dboper.DbOperWrapper;
import com.adrninistrator.jacg.dto.compatibility.ClassProviderInfo;
import com.adrninistrator.jacg.runner.base.AbstractRunner;
import com.adrninistrator.javacg2.common.JavaCG2Constants;
import com.adrninistrator.javacg2.util.JavaCG2FileUtil;
import com.adrninistrator.javacg2.util.JavaCG2Util;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.BufferedWriter;
import java.io.File;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;

/**
 * @author adrninistrator
 * @date 2026/8/8
 * @description: 类提供方反查入口类
 * 查询指定类名在主库（当前项目jar集）与全部环境库（other_h2_db_path.properties 配置的JDK/Tomcat/依赖库）中由哪个jar提供，
 * 用于兼容性分析时回答"目标环境中该类是否存在、由谁提供"（如 jakarta.annotation.PostConstruct 由 tomcat-annotations-api 提供）
 * 表名固定无后缀（与快速模式写库一致），环境库以只读模式访问
 */
public class RunnerQueryClassProvider extends AbstractRunner {
    private static final Logger logger = LoggerFactory.getLogger(RunnerQueryClassProvider.class);

    public static final String RESULT_FILE_NAME = "类提供方查询结果" + JavaCG2Constants.EXT_MD;

    private static final String OUTPUT_DOWNWARD_DIR = "class_provider_query";

    // 待查询的类名列表（完整类名）
    private final List<String> classNames;

    private List<DbOperWrapper> otherDbOperWrapperList;

    public RunnerQueryClassProvider(ConfigureWrapper configureWrapper, List<String> classNames) {
        super(configureWrapper);
        this.classNames = classNames;
    }

    @Override
    protected void configConfigureWrapper(ConfigureWrapper configureWrapper) {
        // 使用H2数据库文件，app.name留空（表名固定为 jacg_关键字，与快速模式写库一致）
        configureWrapper.useEmptyAppNameH2Db();
    }

    @Override
    protected boolean preHandle() {
        if (JavaCG2Util.isCollectionEmpty(classNames)) {
            logger.error("未指定待查询的类名");
            return false;
        }

        // 创建保存输出文件的目录
        if (!createOutputDir(JACGConstants.DIR_OUTPUT_JAR_COMPATIBILITY, OUTPUT_DOWNWARD_DIR)) {
            return false;
        }

        // 生成环境库数据库包装类列表（只读模式）
        otherDbOperWrapperList = genOtherDbOperWrapperList();
        return true;
    }

    @Override
    protected void handle() {
        // key 类名，value 提供方信息列表（含来源库说明）
        Map<String, List<String>> providerMap = new LinkedHashMap<>();
        for (String className : classNames) {
            if (StringUtils.isNotBlank(className)) {
                providerMap.put(className.trim(), new ArrayList<>());
            }
        }

        // 查主库
        queryOneDb(dbOperWrapper, "主库", providerMap);

        // 查全部环境库
        for (int i = 0; i < otherDbOperWrapperList.size(); i++) {
            DbOperWrapper otherDbOperWrapper = otherDbOperWrapperList.get(i);
            String dbSource = "环境库" + (i + 1) + "（" + otherDbOperWrapper.getDbOperator().getDbConfInfo().getDbH2FilePath() + "）";
            queryOneDb(otherDbOperWrapper, dbSource, providerMap);
        }

        // 写结果文件
        if (!writeResultFile(providerMap)) {
            recordTaskFail();
        }
    }

    // 在一个库中查询全部指定类的提供方
    private void queryOneDb(DbOperWrapper dbOperWrapper, String dbSource, Map<String, List<String>> providerMap) {
        StringBuilder sqlPlaceholders = new StringBuilder();
        List<String> queryClassNames = new ArrayList<>(providerMap.keySet());
        for (int i = 0; i < queryClassNames.size(); i++) {
            if (i > 0) {
                sqlPlaceholders.append(",");
            }
            sqlPlaceholders.append("?");
        }

        String sql = "select ci." + DC.CI_CLASS_NAME + ", j." + DC.JI_JAR_FULL_PATH + ", j." + DC.JI_INNER_JAR_PATH +
                " from " + DbTableInfoEnum.DTIE_CLASS_INFO.getTableName() + " ci" +
                " join " + DbTableInfoEnum.DTIE_JAR_INFO.getTableName() + " j" +
                " on ci." + DC.CI_JAR_NUM + " = j." + DC.JI_JAR_NUM +
                " where ci." + DC.CI_CLASS_NAME + " in (" + sqlPlaceholders + ")";
        sql = dbOperWrapper.formatSql(sql, false);

        List<ClassProviderInfo> providerInfoList = dbOperWrapper.getDbOperator().queryList(sql, ClassProviderInfo.class, queryClassNames.toArray());
        for (ClassProviderInfo providerInfo : providerInfoList) {
            List<String> providerList = providerMap.get(providerInfo.getClassName());
            if (providerList == null) {
                continue;
            }
            String provider = dbSource + "：" + providerInfo.getJarFullPath() +
                    (StringUtils.isNotBlank(providerInfo.getInnerJarPath()) ? "（内部路径：" + providerInfo.getInnerJarPath() + "）" : "");
            if (!providerList.contains(provider)) {
                providerList.add(provider);
            }
        }
        logger.info("在 {} 中查询到 {} 条类提供方记录", dbSource, providerInfoList.size());
    }

    // 写结果文件
    private boolean writeResultFile(Map<String, List<String>> providerMap) {
        String filePath = currentOutputDirPath + File.separator + RESULT_FILE_NAME;
        try (BufferedWriter writer = JavaCG2FileUtil.genBufferedWriter(filePath)) {
            StringBuilder sb = new StringBuilder(4096);
            sb.append("# 类提供方查询结果\n\n");
            sb.append("|类名|是否存在|提供方|\n|---|---|---|\n");
            int existsCount = 0;
            for (Map.Entry<String, List<String>> entry : providerMap.entrySet()) {
                List<String> providerList = entry.getValue();
                if (providerList.isEmpty()) {
                    sb.append("|").append(entry.getKey()).append("|不存在|主库与全部环境库中均未找到|\n");
                    logger.warn("类在主库与全部环境库中均不存在 {}", entry.getKey());
                } else {
                    existsCount++;
                    sb.append("|").append(entry.getKey()).append("|存在|").append(StringUtils.join(providerList, "<br>")).append("|\n");
                }
            }
            sb.append("\n共查询 ").append(providerMap.size()).append(" 个类，存在 ").append(existsCount)
                    .append(" 个，不存在 ").append(providerMap.size() - existsCount).append(" 个\n");
            writer.write(sb.toString());
            logger.info("类提供方查询结果文件生成完毕 {}", filePath);
            return true;
        } catch (Exception e) {
            logger.error("写类提供方查询结果文件失败 {} ", filePath, e);
            return false;
        }
    }

    // 生成环境库的数据库包装类列表（只读模式）
    private List<DbOperWrapper> genOtherDbOperWrapperList() {
        List<String> otherH2DbFilePathList = configureWrapper.getOtherConfigList(OtherConfigFileUseListEnum.OCFULE_COMPATIBILITY_OTHER_H2_DB_PATH);
        List<DbOperWrapper> otherDbOperWrapperList = new ArrayList<>();
        if (JavaCG2Util.isCollectionEmpty(otherH2DbFilePathList)) {
            return otherDbOperWrapperList;
        }
        for (String h2DbFilePath : otherH2DbFilePathList) {
            ConfigureWrapper tmpConfigureWrapper = new ConfigureWrapper();
            // 使用H2数据库文件，app.name留空（表名固定为 jacg_关键字）
            tmpConfigureWrapper.useEmptyAppNameH2Db();
            tmpConfigureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_H2_FILE_PATH, h2DbFilePath);
            // 访问其他H2数据库时，使用只读模式
            DbOperWrapper tmpDbOperWrapper = DbInitializer.genDbOperWrapper(tmpConfigureWrapper, false, true, this);
            otherDbOperWrapperList.add(tmpDbOperWrapper);
        }
        return otherDbOperWrapperList;
    }

    @Override
    protected boolean checkH2DbFile() {
        // 检查H2数据库文件是否可写，不允许文件不存在
        return checkH2DbFileWritable(false);
    }

    @Override
    protected boolean handleDb() {
        return true;
    }

    @Override
    // 结束前的处理
    protected void beforeExit() {
        super.beforeExit();
        // 结束前关闭环境库数据源
        if (otherDbOperWrapperList != null) {
            for (DbOperWrapper tmpDbOperWrapper : otherDbOperWrapperList) {
                tmpDbOperWrapper.getDbOperator().closeDs(this);
            }
        }
    }
}
