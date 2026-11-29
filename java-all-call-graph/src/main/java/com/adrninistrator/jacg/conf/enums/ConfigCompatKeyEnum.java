package com.adrninistrator.jacg.conf.enums;

import com.adrninistrator.jacg.common.enums.InputDirEnum;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.javacg2.conf.enums.interfaces.MainConfigInterface;

/**
 * 兼容性检查相关的主配置参数（2026-11-06）
 *
 * <p>与 {@link ConfigKeyEnum}（_jacg_config/config.properties）分离，独立保存在
 * _jacg_config/compat.properties，便于按兼容性检查场景单独维护与下发。
 *
 * @author adrninistrator
 * @since 4.1.2.3
 */
public enum ConfigCompatKeyEnum implements MainConfigInterface {
    CKE_COMPAT_NODB_MODE("compat.nodb.mode",
            new String[]{"无主库模式",
                    "nodb=类级/方法级均使用内存索引，并保留解析产物（默认）",
                    "nodb-no-retain=同上，但不保留解析产物（methodLevelDb 固定查询不可用）",
                    "db=方法级写完整主库（可用任意SQL），类级使用 class-only H2"},
            String.class, false, "nodb"),
    CKE_COMPAT_FOCUSED_DB_KEEP_NUM("compat.focused.db.keep.num",
            new String[]{"方法级深挖（focused小库）生成成功后，保留 build 目录下最近的几个小库文件（含本次生成）",
                    "小库文件为一次性的方法级H2（291 jar 约500MB），自动深挖每次都会生成新的时间戳文件，长期使用会占用较多磁盘",
                    "默认保留3个；设置为0时只保留本次生成的，删除更早的小库"},
            Integer.class, false, "3"),
    CKE_COMPAT_NOISE_RULE("compat.noise.rule",
            new String[]{"兼容性检查的方法/字段级检查是否启用编译器产物噪音规则（动态代理类/access$与lambda$合成方法/枚举values与valueOf/桥接签名差异/常量内联疑似）",
                    "启用时命中的记录降级到单独结果文件（b.3/c.3），不进入b.2/c.2人工复核，保留审计痕迹；关闭时行为与旧版一致"},
            Boolean.class, false, Boolean.TRUE.toString()),
    CKE_COMPAT_CHECK_CALLER_ISSUE("compat.check.caller.issue",
            new String[]{"方法级检查是否检查调用方相关问题（private/protected/default 可见性、static 与被调用类型不一致）",
                    "关闭时只输出类未找到（b.1）和方法未找到（b.2/b.3），不输出可见性/static 类记录",
                    "关闭后结果只覆盖所选问题类型，不代表全量检查；默认开启"},
            Boolean.class, false, Boolean.TRUE.toString()),
    CKE_COMPAT_OUTPUT_EXCEL("compat.output.excel",
            new String[]{"兼容性检查结果的文本文件是否同时转换为Excel文件",
                    "自动化调用/MCP场景通常只需要Markdown/文本结果；关闭后可省去每个非空结果文件的转换耗时",
                    "默认开启（与旧版行为一致）"},
            Boolean.class, false, Boolean.TRUE.toString()),
    CKE_COMPAT_AUTO_DEEP_DIVE("compat.auto.deep.dive",
            new String[]{"兼容性检查分层聚合后是否对需人工确认的决策单元自动执行focused可达性判定（生成方法级小库并判定\"会不会执行到\"）",
                    "启用时人工确认清单（4.人工确认清单）增加\"可达性判定(自动)\"列（可达(框架入口)→A/静态不可达→C等），完整判定明细见结果目录focused_db_report.md",
                    "成本约每单元13秒（需人工确认单元通常为个位数到几十个）；判定失败不影响检查结果（该列为空）；默认关闭"},
            Boolean.class, false, Boolean.FALSE.toString()),
    CKE_COMPAT_TRACE_DEPTH_LIMIT("compat.trace.depth.limit",
            new String[]{"兼容性检查场景：类级依赖链向上追溯与 focused 可达性判定的深度上限，小于等于0代表不限制",
                    "默认20"},
            Integer.class, false, "20"),
    CKE_COMPAT_BASELINE_DIR("compat.baseline.dir",
            new String[]{"升级前全量发布包根目录（直接含 jar，或按 compat.package.jar.relative.paths 配置 jar 目录）",
                    "配置后对缺失类附加“升级前是否存在”判断：旧包有、新包无 → 升级删除；旧包也无 → 历史遗留",
                    "空值表示不启用基线比对；默认空"},
            String.class, false, ""),
    CKE_COMPAT_PARALLEL_ENABLE("compat.parallel.enable",
            new String[]{"是否允许兼容性检查准备阶段并行（旧包/新包解压与目录识别等）",
                    "默认true；即使开启，执行前也会检查堆/物理内存，不足时自动回退串行"},
            Boolean.class, false, Boolean.TRUE.toString()),
    CKE_COMPAT_UNPACK_KEEP_NUM("compat.unpack.keep.num",
            new String[]{"兼容性检查输入包解压目录（_jacg_unpack/<projectId>）保留数量",
                    "旧包/新包自动解压后，只保留最近 N 个目录，更早的自动删除",
                    "默认3；至少保留本次使用的旧包/新包目录"},
            Integer.class, false, "3"),
    CKE_COMPAT_PACKAGE_JAR_RELATIVE_PATHS("compat.package.jar.relative.paths",
            new String[]{"升级前/后发布包中 jar 所在目录的相对路径（逗号分隔）",
                    "如 apps,lib,BOOT-INF/lib；不限定具体目录名，由配置决定",
                    "为空时使用发布包根目录（javacg2 递归扫描）；配置的相对路径不存在时回退根目录",
                    "默认空"},
            String.class, false, ""),
    ;

    // 参数key
    private final String key;
    // 参数描述
    private final String[] descriptions;
    // 参数类型
    private final Class<?> type;
    // 是否不允许为空
    private final boolean notBlank;
    // 默认值
    private final String defaultValue;

    ConfigCompatKeyEnum(String key, String[] descriptions, Class<?> type, boolean notBlank, String defaultValue) {
        this.key = key;
        this.descriptions = descriptions;
        this.type = type;
        this.notBlank = notBlank;
        this.defaultValue = defaultValue;
    }

    @Override
    public String getEnumConstantName() {
        return name();
    }

    @Override
    public String getKey() {
        return key;
    }

    @Override
    public String[] getDescriptions() {
        return descriptions;
    }

    @Override
    public String getConfigPrintInfo() {
        return key + " " + ConfigCompatKeyEnum.class.getSimpleName() + "." + name();
    }

    @Override
    public String genConfigUsage() {
        return doGenConfigUsage(ConfigureWrapper.class);
    }

    @Override
    public Class<?> getType() {
        return type;
    }

    @Override
    public boolean isNotBlank() {
        return notBlank;
    }

    @Override
    public String getDefaultValue() {
        return defaultValue;
    }

    @Override
    public String toString() {
        return key;
    }

    @Override
    public String getFileName() {
        return InputDirEnum.IDE_CONFIG.getDirName() + "/compat.properties";
    }
}