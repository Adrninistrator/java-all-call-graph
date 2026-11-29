package com.adrninistrator.jacg.compatibility.diff;

/**
 * 兼容性检查两期结果对比的完整差异（2026-10-18）
 * <p>
 * 三个维度各自独立：类级（引用类|缺失类）、方法级（调用方法|被调用方法，b.2问题+b.3噪音合并）、
 * 字段级（使用字段的方法|字段所在类|字段名，c.2问题+c.3噪音合并）。
 * 某维度未对比时对应section为null（如某期未执行方法级检查），说明见对应note字段。
 *
 * @author adrninistrator
 * @since 4.1.2.3
 */
public class CompatDiffResult {

    // 类级对比结果（两期均为类级分析包目录时非null）
    private final CompatDiffSection classSection;

    // 方法级对比结果（两期均有方法级结果时非null）
    private final CompatDiffSection methodSection;

    // 字段级对比结果（两期均有方法级结果时非null；字段级结果文件与方法级位于同一目录）
    private final CompatDiffSection fieldSection;

    // 方法级未对比时的说明（null代表已对比）
    private final String methodLevelNote;

    // 字段级未对比时的说明（null代表已对比）
    private final String fieldLevelNote;

    public CompatDiffResult(CompatDiffSection classSection, CompatDiffSection methodSection,
                            CompatDiffSection fieldSection, String methodLevelNote, String fieldLevelNote) {
        this.classSection = classSection;
        this.methodSection = methodSection;
        this.fieldSection = fieldSection;
        this.methodLevelNote = methodLevelNote;
        this.fieldLevelNote = fieldLevelNote;
    }

    public CompatDiffSection getClassSection() {
        return classSection;
    }

    public CompatDiffSection getMethodSection() {
        return methodSection;
    }

    public CompatDiffSection getFieldSection() {
        return fieldSection;
    }

    public String getMethodLevelNote() {
        return methodLevelNote;
    }

    public String getFieldLevelNote() {
        return fieldLevelNote;
    }
}
