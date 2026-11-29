package com.adrninistrator.jacg.compatibility.diff;

import java.util.List;

/**
 * 兼容性检查两期结果的严格文件对比结果（逐文件字节级）
 *
 * <p>与 {@link CompatResultDiff#diff(String, String)} 的“缺失记录集合”口径不同：
 * 本结果覆盖文件存在性（如 a.* 是否产出）、文本后缀（如 catch 守卫标注）、行顺序、
 * 表头/列变化——即“逐文件完全一致”的审计口径。
 *
 * @author adrninistrator
 * @since 4.1.2.3
 */
public class CompatStrictDiffResult {

    // 两期共同参与对比的文件数（存在性一致的 .md/.tsv 结果文件）
    private final int comparedFiles;
    // 内容完全一致的文件数
    private final int identicalFiles;
    // 仅旧期存在（新期缺失）
    private final List<String> missingFiles;
    // 仅新期存在（旧期没有）
    private final List<String> extraFiles;
    // 两期同名但内容不同
    private final List<String> differentFiles;

    public CompatStrictDiffResult(int comparedFiles, int identicalFiles, List<String> missingFiles,
                                  List<String> extraFiles, List<String> differentFiles) {
        this.comparedFiles = comparedFiles;
        this.identicalFiles = identicalFiles;
        this.missingFiles = missingFiles;
        this.extraFiles = extraFiles;
        this.differentFiles = differentFiles;
    }

    /**
     * 是否逐文件完全一致（无缺失、无新增、无内容差异）
     */
    public boolean isPassed() {
        return missingFiles.isEmpty() && extraFiles.isEmpty() && differentFiles.isEmpty();
    }

    public int getComparedFiles() {
        return comparedFiles;
    }

    public int getIdenticalFiles() {
        return identicalFiles;
    }

    public List<String> getMissingFiles() {
        return missingFiles;
    }

    public List<String> getExtraFiles() {
        return extraFiles;
    }

    public List<String> getDifferentFiles() {
        return differentFiles;
    }
}