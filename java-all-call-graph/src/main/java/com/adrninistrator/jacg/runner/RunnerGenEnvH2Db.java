package com.adrninistrator.jacg.runner;

import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.conf.enums.ConfigDbKeyEnum;
import com.adrninistrator.javacg2.conf.JavaCG2ConfigureWrapper;
import com.adrninistrator.javacg2.conf.enums.JavaCG2ConfigKeyEnum;

/**
 * @author adrninistrator
 * @date 2026/8/18
 * @description: 生成基础环境（JDK/Tomcat/依赖库等）的H2数据库文件（兼容模式仅类解析），供Jar兼容性检查的other_h2_db_path使用
 * 参数通过构造函数注入（不通过main的args），供CLI与jacg-server内嵌调用共用
 * 解析jmod文件时自动指定输出根目录（缺省不允许解析jmod，曾导致环境库静默为空）
 */
public class RunnerGenEnvH2Db extends RunnerWriteDbCompatibilityMode {

    // 解析jmod文件时的输出根目录（合并jar的中间目录），使用系统临时目录下的固定子目录
    private static final String JMOD_OUTPUT_ROOT_DIR = "./build/jacg_env_jmod_out";

    /**
     * @param envJarOrDirPath 待解析的jar文件或目录路径（支持jmods目录）
     * @param h2DbFilePath    生成的H2数据库文件路径
     */
    public RunnerGenEnvH2Db(String envJarOrDirPath, String h2DbFilePath) {
        this(new JavaCG2ConfigureWrapper(false, null), new ConfigureWrapper(false, null), envJarOrDirPath, h2DbFilePath);
    }

    public RunnerGenEnvH2Db(JavaCG2ConfigureWrapper javaCG2ConfigureWrapper, ConfigureWrapper configureWrapper,
                            String envJarOrDirPath, String h2DbFilePath) {
        super(genJavaCG2ConfigureWrapper(javaCG2ConfigureWrapper, envJarOrDirPath),
                genConfigureWrapper(configureWrapper, h2DbFilePath));
    }

    // 生成解析jmod文件需要的配置参数（自动指定输出根目录，避免缺省不允许解析jmod导致环境库静默为空）
    private static JavaCG2ConfigureWrapper genJavaCG2ConfigureWrapper(JavaCG2ConfigureWrapper javaCG2ConfigureWrapper, String envJarOrDirPath) {
        javaCG2ConfigureWrapper.setOtherConfigList(com.adrninistrator.javacg2.conf.enums.JavaCG2OtherConfigFileUseListEnum.OCFULE_JAR_DIR,
                envJarOrDirPath);
        String currentOutputRootPath = javaCG2ConfigureWrapper.getMainConfig(JavaCG2ConfigKeyEnum.CKE_OUTPUT_ROOT_PATH);
        if (currentOutputRootPath == null || currentOutputRootPath.isEmpty()) {
            // 未指定输出根目录时自动兜底（jmod 解析必需；普通 jar 解析不受影响）
            javaCG2ConfigureWrapper.setMainConfig(JavaCG2ConfigKeyEnum.CKE_OUTPUT_ROOT_PATH, JMOD_OUTPUT_ROOT_DIR);
        }
        return javaCG2ConfigureWrapper;
    }

    // 生成环境库H2数据库配置
    private static ConfigureWrapper genConfigureWrapper(ConfigureWrapper configureWrapper, String h2DbFilePath) {
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_USE_H2, Boolean.TRUE.toString());
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_H2_FILE_PATH, h2DbFilePath);
        // 环境库生成后由 server 重命名临时目录；关闭异步 H2 收缩，避免收缩任务在 rename 后
        // 重新创建 *_generating 目录（D6：成功后残留 12K 空 H2 文件）
        configureWrapper.setMainConfig(ConfigDbKeyEnum.CDKE_DB_H2_COMPACT, Boolean.FALSE.toString());
        return configureWrapper;
    }

    @Override
    protected void configConfigureWrapper(ConfigureWrapper configureWrapper) {
        // 使用H2数据库文件，app.name留空（表名固定为 jacg_关键字）
        configureWrapper.useEmptyAppNameH2Db();
    }
}
