package com.adrninistrator.jacg.compatibility.handler;

import com.adrninistrator.jacg.compatibility.JarKindEnum;
import com.adrninistrator.jacg.dboper.DbOperWrapper;
import com.adrninistrator.jacg.dto.compatibility.ClassJarInfo;
import com.adrninistrator.jacg.dto.writedb.WriteDbData4JarInfo;
import com.adrninistrator.jacg.handler.jarinfo.JarInfoHandler;

import java.util.ArrayList;
import java.util.Collection;
import java.util.List;
import java.util.Map;

/**
 * 基于 class-only H2 的类级数据源（2026-11-07）
 * 行为与原 CompatibilityEvidenceHandler/JarInfoHandler 调用完全一致。
 *
 * @author adrninistrator
 * @date 2026/11/7
 */
public class DbCompatClassDataProvider implements CompatClassDataProvider {

    private final DbOperWrapper dbOperWrapper;
    private final CompatibilityEvidenceHandler evidenceHandler;

    public DbCompatClassDataProvider(DbOperWrapper dbOperWrapper) {
        this.dbOperWrapper = dbOperWrapper;
        this.evidenceHandler = new CompatibilityEvidenceHandler(dbOperWrapper);
    }

    public DbCompatClassDataProvider setProjectClassExpression(com.adrninistrator.jacg.compatibility.ProjectClassExpression projectClassExpression) {
        evidenceHandler.setProjectClassExpression(projectClassExpression);
        return this;
    }

    @Override
    public Map<String, JarKindEnum> queryClassJarKindList(List<String> classNames) {
        return evidenceHandler.queryClassJarKindList(classNames);
    }

    @Override
    public List<ClassJarInfo> queryClassJarInfoList(List<String> classNames) {
        return evidenceHandler.queryClassJarInfoList(classNames);
    }

    @Override
    public long countClassReferences(String erClassNameLike, String eeClassNameLike) {
        return evidenceHandler.countClassReferences(erClassNameLike, eeClassNameLike);
    }

    @Override
    public long countReferencingClassesBySimpleClassNames(Collection<String> referencedSimpleClassNames) {
        return evidenceHandler.countReferencingClassesBySimpleClassNames(referencedSimpleClassNames);
    }

    @Override
    public String querySimpleClassName(String className) {
        return dbOperWrapper.querySimpleClassName(className);
    }

    @Override
    public List<String> queryAllJarFullPathList() {
        List<String> resultList = new ArrayList<>();
        try (JarInfoHandler jarInfoHandler = new JarInfoHandler(dbOperWrapper)) {
            List<WriteDbData4JarInfo> jarInfoList = jarInfoHandler.queryAllJarInfo();
            if (jarInfoList != null) {
                for (WriteDbData4JarInfo jarInfo : jarInfoList) {
                    resultList.add(jarInfo.getJarFullPath());
                }
            }
        }
        return resultList;
    }
}