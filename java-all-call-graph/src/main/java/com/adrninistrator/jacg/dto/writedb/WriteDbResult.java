package com.adrninistrator.jacg.dto.writedb;

import com.adrninistrator.jacg.handler.writedb.AbstractWriteDbHandler;
import com.adrninistrator.javacg2.common.JavaCG2Constants;
import com.adrninistrator.javacg2.dto.counter.JavaCG2Counter;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * @author adrninistrator
 * @date 2024/5/16
 * @description: 写数据库的结果信息
 */
public class WriteDbResult {

    // 记录写数据库记录的次数
    private final Map<String, JavaCG2Counter> writeDbNumMap = new HashMap<>();

    // 记录写文件记录的次数
    private final Map<String, JavaCG2Counter> writeFileNumMap = new HashMap<>();

    // 记录处理失败的次数
    private final Map<String, JavaCG2Counter> failNumMap = new HashMap<>();

    // 记录写入数据库的类
    private final Map<String, AbstractWriteDbHandler<?>> writeDbHandlerMap = new HashMap<>();

    // 记录已经写入的数据库表枚举名
    private final Set<String> writtenDbTableEnumNameSet = new HashSet<>();

    // 解析阶段（java-callgraph2生成中间文件）耗时，单位毫秒
    private long parseSpendMillis;

    // 写库阶段耗时，单位毫秒（写数据库总耗时减去解析阶段耗时）
    private long writeDbSpendMillis;

    // 写数据库总耗时，单位毫秒
    private long totalSpendMillis;

    // 写数据库各步骤耗时，按执行顺序记录（同一步骤可能执行多次，如等待写库任务完毕）
    private final List<WriteDbStepSpend> stepSpendList = new ArrayList<>();

    /**
     * 记录一个步骤的耗时
     *
     * @param stepName    步骤名称
     * @param spendMillis 步骤耗时，单位毫秒
     */
    public void recordStepSpend(String stepName, long spendMillis) {
        stepSpendList.add(new WriteDbStepSpend(stepName, spendMillis));
    }

    /**
     * 按步骤名汇总耗时（同名步骤耗时累加），key保持步骤首次出现的顺序
     *
     * @return key: 步骤名称，value: 步骤耗时，单位毫秒
     */
    public Map<String, Long> getStepSpendMap() {
        Map<String, Long> stepSpendMap = new LinkedHashMap<>();
        for (WriteDbStepSpend stepSpend : stepSpendList) {
            stepSpendMap.merge(stepSpend.getStepName(), stepSpend.getSpendMillis(), Long::sum);
        }
        return stepSpendMap;
    }

    /**
     * 生成写数据库耗时拆分的文本信息（解析阶段/写库阶段/总耗时/各步骤耗时），供日志打印或外部比较使用
     *
     * @return 耗时拆分的文本信息
     */
    public String genStepSpendText() {
        StringBuilder stringBuilder = new StringBuilder();
        stringBuilder.append("解析阶段（java-callgraph2生成中间文件）耗时: ").append(parseSpendMillis).append(" 毫秒").append(JavaCG2Constants.NEW_LINE);
        stringBuilder.append("写库阶段耗时（总耗时减去解析阶段耗时）: ").append(writeDbSpendMillis).append(" 毫秒").append(JavaCG2Constants.NEW_LINE);
        stringBuilder.append("写数据库总耗时: ").append(totalSpendMillis).append(" 毫秒").append(JavaCG2Constants.NEW_LINE);
        stringBuilder.append("各步骤耗时（毫秒）:");
        for (Map.Entry<String, Long> entry : getStepSpendMap().entrySet()) {
            stringBuilder.append(JavaCG2Constants.NEW_LINE).append(entry.getKey()).append(": ").append(entry.getValue());
        }
        return stringBuilder.toString();
    }

    public Map<String, JavaCG2Counter> getWriteDbNumMap() {
        return writeDbNumMap;
    }

    public Map<String, JavaCG2Counter> getWriteFileNumMap() {
        return writeFileNumMap;
    }

    public Map<String, JavaCG2Counter> getFailNumMap() {
        return failNumMap;
    }

    public Map<String, AbstractWriteDbHandler<?>> getWriteDbHandlerMap() {
        return writeDbHandlerMap;
    }

    public Set<String> getWrittenDbTableEnumNameSet() {
        return writtenDbTableEnumNameSet;
    }

    public long getParseSpendMillis() {
        return parseSpendMillis;
    }

    public void setParseSpendMillis(long parseSpendMillis) {
        this.parseSpendMillis = parseSpendMillis;
    }

    public long getWriteDbSpendMillis() {
        return writeDbSpendMillis;
    }

    public void setWriteDbSpendMillis(long writeDbSpendMillis) {
        this.writeDbSpendMillis = writeDbSpendMillis;
    }

    public long getTotalSpendMillis() {
        return totalSpendMillis;
    }

    public void setTotalSpendMillis(long totalSpendMillis) {
        this.totalSpendMillis = totalSpendMillis;
    }

    public List<WriteDbStepSpend> getStepSpendList() {
        return stepSpendList;
    }
}
