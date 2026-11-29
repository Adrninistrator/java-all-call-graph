package com.adrninistrator.jacg.compatibility.result;

import com.adrninistrator.jacg.compatibility.CompatibilityPriorityEnum;
import com.adrninistrator.jacg.compatibility.runner.RunnerJarCompatibilityCheckFast;
import com.adrninistrator.javacg2.common.JavaCG2Constants;
import com.adrninistrator.javacg2.util.JavaCG2FileUtil;
import com.adrninistrator.javacg2.util.JavaCG2Util;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.File;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

/**
 * @author adrninistrator
 * @date 2026/8/16
 * @description: 兼容性检查结果文件读取器（类级）
 * 解析检查结果三文件（人工复核/链空汇总/全量，列定义见 RunnerJarCompatibilityCheckFast.FILE_HEADER_ARRAY）为结构化记录，
 * 支持按类名/优先级/链经过类过滤——替代 grep，作为"经过某类的链"等程序化消费与下游工具的记录来源
 */
public class CompatResultReader {
    private static final Logger logger = LoggerFactory.getLogger(CompatResultReader.class);

    private final List<CompatResultRecord> allRecords;

    /**
     * 解析指定的结果文件（人工复核/链空汇总/全量均可），全部记录读入内存
     *
     * @param resultFilePath 结果文件完整路径
     */
    public CompatResultReader(String resultFilePath) {
        allRecords = parse(resultFilePath);
    }

    /**
     * 解析结果文件为记录列表（静态方法）
     *
     * @param resultFilePath 结果文件完整路径
     * @return 记录列表；文件不存在/为空/仅表头时返回空列表
     */
    public static List<CompatResultRecord> parse(String resultFilePath) {
        // JavaCG2FileUtil.readFile2List 对不存在的文件会抛异常，先判断文件是否存在
        if (!new File(resultFilePath).isFile()) {
            logger.warn("结果文件不存在 {}", resultFilePath);
            return Collections.emptyList();
        }
        List<String> lineList = JavaCG2FileUtil.readFile2List(resultFilePath);
        if (JavaCG2Util.isCollectionEmpty(lineList)) {
            logger.warn("结果文件内容为空 {}", resultFilePath);
            return Collections.emptyList();
        }

        List<CompatResultRecord> recordList = new ArrayList<>(lineList.size());
        for (String line : lineList) {
            if (line == null || line.isEmpty() || RunnerJarCompatibilityCheckFast.FILE_HEADER.equals(line)) {
                // 跳过空行与表头行
                continue;
            }
            String[] columns = line.split(JavaCG2Constants.FLAG_TAB, -1);
            // 列数下限校验（兼容列尾追加：如A2引用位置列；列数不少于记录字段数即可，追加列不参与记录解析）
            if (columns.length < CompatResultRecord.COLUMN_NUM) {
                logger.warn("结果文件行列数少于 {}，跳过 {} {}", CompatResultRecord.COLUMN_NUM, resultFilePath, line);
                continue;
            }
            recordList.add(new CompatResultRecord(columns[0], columns[1], columns[2], columns[3], columns[4], columns[5], columns[6], columns[7]));
        }
        logger.info("解析结果文件 {} 记录数 {}", resultFilePath, recordList.size());
        return recordList;
    }

    /**
     * 获取全部记录
     *
     * @return
     */
    public List<CompatResultRecord> getAllRecords() {
        return allRecords;
    }

    /**
     * 查询引用类或被引用类为指定类的记录
     *
     * @param className 类名（引用类名或被引用类名精确匹配）
     * @return
     */
    public List<CompatResultRecord> queryByClassName(String className) {
        List<CompatResultRecord> resultList = new ArrayList<>();
        for (CompatResultRecord record : allRecords) {
            if (className.equals(record.getErClassName()) || className.equals(record.getEeClassName())) {
                resultList.add(record);
            }
        }
        return resultList;
    }

    /**
     * 查询依赖链经过指定类的记录（按链节点匹配，含被引用的缺失类）
     *
     * @param className 类名
     * @return
     */
    public List<CompatResultRecord> queryChainsThroughClass(String className) {
        List<CompatResultRecord> resultList = new ArrayList<>();
        for (CompatResultRecord record : allRecords) {
            if (record.isChainThroughClass(className)) {
                resultList.add(record);
            }
        }
        return resultList;
    }

    /**
     * 查询指定优先级的记录
     *
     * @param priority 优先级枚举
     * @return
     */
    public List<CompatResultRecord> queryByPriority(CompatibilityPriorityEnum priority) {
        List<CompatResultRecord> resultList = new ArrayList<>();
        for (CompatResultRecord record : allRecords) {
            if (priority.getCode().equals(record.getPriority())) {
                resultList.add(record);
            }
        }
        return resultList;
    }

    /**
     * 按缺失类的根包名过滤记录（被引用类名以指定前缀开头）
     *
     * @param eePackagePrefix 被引用类包名前缀（如 "javax.servlet."）
     * @return
     */
    public List<CompatResultRecord> queryByEePackagePrefix(String eePackagePrefix) {
        List<CompatResultRecord> resultList = new ArrayList<>();
        for (CompatResultRecord record : allRecords) {
            if (record.getEeClassName() != null && record.getEeClassName().startsWith(eePackagePrefix)) {
                resultList.add(record);
            }
        }
        return resultList;
    }
}
