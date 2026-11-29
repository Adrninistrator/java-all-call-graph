package com.adrninistrator.jacg.compatibility.diff;

import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * 兼容性检查两期结果对比的单个维度差异（2026-10-18）
 * <p>
 * 记录键的两期集合差异：新增（新有旧无——回归风险需排查）与消失（旧有新无——已修复或已忽略），
 * 按缺失根包聚合并附示例记录。一个维度对应一个本类实例（类级/方法级/字段级）。
 *
 * @author adrninistrator
 * @since 4.1.2.3
 */
public class CompatDiffSection {

    // 旧期记录数（键去重后）
    private final int oldRecordNum;

    // 新期记录数（键去重后）
    private final int newRecordNum;

    // 新增记录数（新有旧无）
    private final int addedNum;

    // 消失记录数（旧有新无）
    private final int removedNum;

    // 不变记录数
    private final int unchangedNum;

    // 新增记录按缺失根包聚合（根包 → 数量）
    private final Map<String, Integer> addedByRoot;

    // 消失记录按缺失根包聚合（根包 → 数量）
    private final Map<String, Integer> removedByRoot;

    // 新增记录示例（格式与维度相关，最多20条）
    private final List<String> addedSamples;

    // 消失记录示例（格式与维度相关，最多20条）
    private final List<String> removedSamples;

    // 新增记录完整键集合（调用方可自行分析）
    private final Set<String> addedKeys;

    // 消失记录完整键集合（调用方可自行分析）
    private final Set<String> removedKeys;

    public CompatDiffSection(int oldRecordNum, int newRecordNum, int addedNum, int removedNum,
                             Map<String, Integer> addedByRoot, Map<String, Integer> removedByRoot,
                             List<String> addedSamples, List<String> removedSamples,
                             Set<String> addedKeys, Set<String> removedKeys) {
        this.oldRecordNum = oldRecordNum;
        this.newRecordNum = newRecordNum;
        this.addedNum = addedNum;
        this.removedNum = removedNum;
        this.unchangedNum = newRecordNum - addedNum;
        this.addedByRoot = addedByRoot == null ? Collections.emptyMap() : addedByRoot;
        this.removedByRoot = removedByRoot == null ? Collections.emptyMap() : removedByRoot;
        this.addedSamples = addedSamples == null ? Collections.emptyList() : addedSamples;
        this.removedSamples = removedSamples == null ? Collections.emptyList() : removedSamples;
        this.addedKeys = addedKeys == null ? Collections.emptySet() : addedKeys;
        this.removedKeys = removedKeys == null ? Collections.emptySet() : removedKeys;
    }

    public int getOldRecordNum() {
        return oldRecordNum;
    }

    public int getNewRecordNum() {
        return newRecordNum;
    }

    public int getAddedNum() {
        return addedNum;
    }

    public int getRemovedNum() {
        return removedNum;
    }

    public int getUnchangedNum() {
        return unchangedNum;
    }

    public Map<String, Integer> getAddedByRoot() {
        return addedByRoot;
    }

    public Map<String, Integer> getRemovedByRoot() {
        return removedByRoot;
    }

    public List<String> getAddedSamples() {
        return addedSamples;
    }

    public List<String> getRemovedSamples() {
        return removedSamples;
    }

    public Set<String> getAddedKeys() {
        return addedKeys;
    }

    public Set<String> getRemovedKeys() {
        return removedKeys;
    }
}
