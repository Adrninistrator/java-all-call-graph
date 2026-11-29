package com.adrninistrator.jacg.conf.enums;

import com.adrninistrator.jacg.common.JACGConstants;
import com.adrninistrator.jacg.common.enums.InputDirEnum;
import com.adrninistrator.jacg.common.enums.OutputDetailEnum;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.findstack.FindCallStackTrace;
import com.adrninistrator.javacg2.conf.enums.interfaces.MainConfigInterface;

/**
 * @author adrninistrator
 * @date 2022/4/20
 * @description:
 */
public enum ConfigKeyEnum implements MainConfigInterface {
    CKE_APP_NAME("app.name",
            new String[]{"当前应用的调用关系写入数据库里的表名后缀",
                    "留空时使用固定表名 jacg_关键字（无后缀，便于跨项目复用与AI查询）",
                    "非空时表名形如 jacg_关键字_app.name（用于多项目共享同一数据库时区分表名）",
                    "不能包含字符-，可使用_"},
            String.class, false, ""),
    CKE_THREAD_NUM("thread.num",
            new String[]{"并发处理线程数量/数据源连接池数量",
                    "若超过了需要处理的任务数量，会使用任务数量作为线程数量"},
            Integer.class, true, "20"),
    CKE_DB_INSERT_BATCH_SIZE("db.insert.batch.size",
            new String[]{"批量写入数据库时每次插入的数量"},
            Integer.class, true, "1000"),
    CKE_DROP_OR_TRUNCATE_TABLE("drop.or.truncate.table",
            new String[]{"在插入数据库表前，对表执行的清理操作 true: DROP，false: TRUNCATE"},
            Boolean.class, false, Boolean.FALSE.toString()),
    CKE_OUTPUT_ROOT_PATH("output.root.path",
            new String[]{"生成方法完整调用链文件的根目录路径，以\"/\"或\"\\\\\"作为分隔符，末尾是否为分隔符不影响",
                    "默认为当前目录"},
            String.class, false, ""),
    CKE_OUTPUT_DIR_FLAG("output.dir.flag",
            new String[]{"生成方法完整调用链文件的目录名中的标志",
                    "完整目录名使用{app.name}{output.dir.flag}_{当前时间}",
                    "默认为空"},
            String.class, false, ""),
    CKE_OUTPUT_DIR_NAME("output.dir.name",
            new String[]{"生成方法完整调用链文件的目录名",
                    "非空时优先使用本参数作为目录名，忽略 " + CKE_OUTPUT_DIR_FLAG.getKey(),
                    "默认为空，使用 " + CKE_OUTPUT_DIR_FLAG.getKey() + " 参数说明的格式"},
            String.class, false, ""),
    CKE_CHECK_JAR_FILE_UPDATED("check.jar.file.updated",
            new String[]{"生成方法完整调用链文件时，若发现jar文件内容发生变化是否退出生成，true: 退出生成，false: 继续生成"},
            Boolean.class, false, Boolean.FALSE.toString()),
    CKE_SKIP_WRITE_DB_WHEN_JAR_NOT_MODIFIED("skip.write.db.when.jar.not.modified",
            new String[]{"需要解析的jar文件没有变化时是否跳过写数据库操作，true：跳过，false：不跳过"},
            Boolean.class, false, Boolean.FALSE.toString()),
    CKE_CALL_GRAPH_OUTPUT_DETAIL("call.graph.output.detail",
            new String[]{"生成方法完整调用链文件时的详细程度",
                    OutputDetailEnum.getValidValuesAndDesc(false)},
            String.class, true, OutputDetailEnum.ODE_1.getDetail()),
    CKE_IGNORE_DUP_CALLEE_IN_ONE_CALLER("ignore.dup.callee.in.one.caller",
            new String[]{"生成向下的方法完整调用链文件时，在一个调用方法中出现多次的被调用方法（包含方法调用业务功能数据），是否忽略",
                    "true: 忽略，false: 不忽略"},
            Boolean.class, false, Boolean.FALSE.toString()),
    CKE_CALL_GRAPH_GEN_STACK_OTHER_FORMS("call.graph.gen.stack.other.forms",
            new String[]{"使用 " + FindCallStackTrace.class.getSimpleName() + " 类生成方法调用堆栈文件时，是否生成其他形式的调用堆栈文件，仅当 " + CKE_CALL_GRAPH_OUTPUT_DETAIL.getKey() + "=" + OutputDetailEnum.ODE_0.getDetail() + " 时支持"},
            Boolean.class, false, Boolean.FALSE.toString()),
    CKE_CALL_GRAPH_GEN_JSON_CALLER("call.graph.gen.json.caller",
            new String[]{"生成向下的方法完整调用链文件时，是否输出JSON格式的方法完整调用链文件"},
            Boolean.class, false, Boolean.FALSE.toString()),
    CKE_GEN_CALL_GRAPH_NUM_LIMIT("gen.call.graph.num.limit",
            new String[]{"生成方法完整调用链文件时，每个方法允许生成的方法调用数量限制，默认为0，小于等于0代表不限制，若需要限制请设置大于0的值"},
            Integer.class, false, "0"),
    CKE_GEN_CALL_GRAPH_DEPTH_LIMIT("gen.call.graph.depth.limit",
            new String[]{"生成方法完整调用链文件时，允许生成的方法完整调用链深度限制，默认为0，小于等于0代表不限制，若需要限制请设置大于0的值"},
            Integer.class, false, "0"),
    CKE_CALL_GRAPH_WRITE_TO_FILE("call.graph.write.to.file",
            new String[]{"生成方法完整调用链文件时，是否将调用链数据写入文件",
                    "不能与 " + JACGConstants.CONFIG_KEY_CALL_GRAPH_RETURN_IN_MEMORY + " 同时设置为false"},
            Boolean.class, false, Boolean.TRUE.toString()),
    CKE_CALL_GRAPH_RETURN_IN_MEMORY(JACGConstants.CONFIG_KEY_CALL_GRAPH_RETURN_IN_MEMORY,
            new String[]{"生成方法完整调用链文件时，是否在内存中返回调用链数据",
                    "不能与 " + CKE_CALL_GRAPH_WRITE_TO_FILE.getKey() + " 开关同时设置为false"},
            Boolean.class, false, Boolean.FALSE.toString()),
    CKE_CALL_GRAPH_FILE_SHORT_MODE("call.graph.file.short.mode",
            new String[]{"生成方法完整调用链文件时，文件名是否使用更短的模式，以避免超过Windows文件系统支持的长度",
                    "若是，则文件名仅包含对应方法的HASH+长度；若否，则文件名还会包含方法的唯一类名及方法名"},
            Boolean.class, false, Boolean.FALSE.toString()),
    CKE_PARSE_SPRING_AOP_INFO("parse.spring.aop.info",
            new String[]{"解析指定的jar文件时，是否需要对Spring AOP相关信息进行解析"},
            Boolean.class, false, Boolean.FALSE.toString()),
    CKE_TEXT_TO_EXCEL_WIDTH_PX("text.to.excel.width.px",
            new String[]{"将生成的文本文件转换为 Excel 文件时的宽度像素"},
            Integer.class, false, "1920"),
    CKE_EL_DEBUG_MODE("el.debug.mode",
            new String[]{"是否开启表达式执行调试模式，若开启会在应用日志中输出表达式执行时的详细信息"},
            Boolean.class, false, Boolean.FALSE.toString()),
    CKE_EL_IGNORE_DATA_MAX_LINE_NUM("el.ignore.data.max.line.num",
            new String[]{"EL表达式忽略数据文件的最大行数，默认10万行"},
            Integer.class, false, "100000"),
    CKE_CALL_GRAPH_GEN_STATS("call.graph.gen.stats",
            new String[]{"生成调用链时是否开启查询打点统计（任务数/单行边查询次数与耗时/去重被展开方法数/边访问重复率），生成结束后输出统计摘要，用于提速决策",
                    "关闭后无统计输出（大项目全量生成时去重方法集合有内存开销，可关闭）"},
            Boolean.class, false, "true"),
    CKE_PARSE_THREAD_NUM("parse.thread.num",
            new String[]{"javacg2并行解析线程数（透传至java-callgraph2的parse.thread.num，默认1=串行；建议4）",
                    "大于1时方法内部处理顺序保持不变，生成文件内容与串行一致；jacg默认注册的扩展类已核对满足并行安全"},
            Integer.class, false, "1"),
//    CKE_CALL_GRAPH_SUPPORT_SPRING_AOP("call.graph.support.spring.aop",
//            new String[]{"生成方法完整调用链文件时，是否需要支持将Spring AOP相关的advice中的方法调用生成到方法完整调用链文件中"},
//            Boolean.class, false, Boolean.FALSE.toString()),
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

    ConfigKeyEnum(String key, String[] descriptions, Class<?> type, boolean notBlank, String defaultValue) {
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
        return key + " " + ConfigKeyEnum.class.getSimpleName() + "." + name();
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
        return InputDirEnum.IDE_CONFIG.getDirName() + "/config.properties";
    }
}
