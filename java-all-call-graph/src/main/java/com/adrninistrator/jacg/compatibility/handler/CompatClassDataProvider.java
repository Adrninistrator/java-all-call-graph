package com.adrninistrator.jacg.compatibility.handler;

import com.adrninistrator.jacg.compatibility.JarKindEnum;
import com.adrninistrator.jacg.dto.compatibility.ClassJarInfo;

import java.util.Collection;
import java.util.List;
import java.util.Map;

/**
 * 类级兼容性检查/分析包的数据源抽象（2026-11-07）
 * <p>
 * 同一套 Triage/分析包逻辑可运行在两种数据源上：
 * - {@link DbCompatClassDataProvider}：class-only H2（现有路径）
 * - {@link com.adrninistrator.jacg.compatibility.nodb.NoDbCompatClassDataProvider}：方法级解析产物（内存路径，用于去掉 class-only 写库）
 *
 * @author adrninistrator
 * @date 2026/11/7
 */
public interface CompatClassDataProvider {

    /**
     * 批量查询类的 jar 归属（应用jar/lib jar/未知）
     */
    Map<String, JarKindEnum> queryClassJarKindList(List<String> classNames);

    /**
     * 查询类的 jar 归属明细（完整类名或唯一类名均可）
     */
    List<ClassJarInfo> queryClassJarInfoList(List<String> classNames);

    /**
     * 统计满足条件的类引用关系数量（参数为 LIKE 模式，现有调用均为“前缀%”）
     */
    long countClassReferences(String erClassNameLike, String eeClassNameLike);

    /**
     * 按被引用类唯一类名统计类引用关系数量
     */
    long countReferencingClassesBySimpleClassNames(Collection<String> referencedSimpleClassNames);

    /**
     * 完整类名 → 唯一类名（简单类名；同名类时返回完整类名）
     */
    String querySimpleClassName(String className);

    /**
     * 全部 jar 完整路径（供声明式 SPI/自动配置扫描）
     */
    List<String> queryAllJarFullPathList();
}