package com.adrninistrator.jacg.compatibility;

import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.conf.enums.ConfigCompatKeyEnum;
import org.apache.commons.lang3.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

/**
 * 兼容性检查无主库模式（2026-11-09）
 * <p>
 * 由原来的 compat.class.check.nodb / compat.method.check.nodb / compat.nodb.retain.parse 三个开关合并而来。
 *
 * @author adrninistrator
 * @date 2026/11/9
 */
public enum CompatNoDbModeEnum {

    // 类级/方法级均使用无主库内存模式，并保留解析产物
    NODB("nodb", true, true, true),
    // 同上，但不保留解析产物（methodLevelDb 固定查询不可用）
    NODB_NO_RETAIN("nodb-no-retain", true, true, false),
    // 方法级写完整主库（可用任意SQL）；类级使用 class-only H2
    DB("db", false, false, false),
    ;

    private static final Logger logger = LoggerFactory.getLogger(CompatNoDbModeEnum.class);

    private final String mode;
    private final boolean useClassCheckNoDb;
    private final boolean useMethodCheckNoDb;
    private final boolean retainParse;

    CompatNoDbModeEnum(String mode, boolean useClassCheckNoDb, boolean useMethodCheckNoDb, boolean retainParse) {
        this.mode = mode;
        this.useClassCheckNoDb = useClassCheckNoDb;
        this.useMethodCheckNoDb = useMethodCheckNoDb;
        this.retainParse = retainParse;
    }

    public String getMode() {
        return mode;
    }

    public boolean isUseClassCheckNoDb() {
        return useClassCheckNoDb;
    }

    public boolean isUseMethodCheckNoDb() {
        return useMethodCheckNoDb;
    }

    public boolean isRetainParse() {
        return retainParse;
    }

    /**
     * 解析配置值；未配置或无法识别时使用默认的 nodb 模式
     */
    public static CompatNoDbModeEnum parse(String value) {
        CompatNoDbModeEnum modeEnum = parseOrNull(value);
        if (modeEnum != null) {
            return modeEnum;
        }
        if (StringUtils.isNotBlank(value)) {
            logger.warn("无主库模式配置值无法识别 {}，按默认 {} 处理", value, NODB.mode);
        }
        return NODB;
    }

    /**
     * 解析配置值
     *
     * @return null: 未配置或无法识别
     */
    public static CompatNoDbModeEnum parseOrNull(String value) {
        if (StringUtils.isBlank(value)) {
            return null;
        }
        for (CompatNoDbModeEnum modeEnum : values()) {
            if (modeEnum.mode.equalsIgnoreCase(value.trim())) {
                return modeEnum;
            }
        }
        return null;
    }

    public static CompatNoDbModeEnum get(ConfigureWrapper configureWrapper) {
        return parse(configureWrapper.getMainConfig(ConfigCompatKeyEnum.CKE_COMPAT_NODB_MODE));
    }
}