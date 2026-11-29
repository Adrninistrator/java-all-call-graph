package test.runbycode.compatibility;

import com.adrninistrator.jacg.compatibility.handler.CompatibilityPreflightChecker;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.conf.enums.ConfigCompatKeyEnum;
import com.adrninistrator.jacg.dto.compatibility.CompatPreflightCheckItem;
import com.adrninistrator.javacg2.conf.JavaCG2ConfigureWrapper;
import org.junit.Assert;
import org.junit.Test;

/**
 * 兼容性检查执行前体检：无主库模式配置项测试
 *
 * @author adrninistrator
 * @date 2026/11/10
 */
public class TestCompatPreflightNoDbMode {

    private static final String ITEM_NAME = "无主库模式配置";

    @Test
    public void $test0NoDbMode() {
        // 合法值
        Assert.assertEquals(CompatPreflightCheckItem.StatusEnum.PASS, findStatus("nodb"));
        Assert.assertEquals(CompatPreflightCheckItem.StatusEnum.PASS, findStatus("NODB-NO-RETAIN"));
        Assert.assertEquals(CompatPreflightCheckItem.StatusEnum.PASS, findStatus("db"));
        // 未配置视为默认值
        Assert.assertEquals(CompatPreflightCheckItem.StatusEnum.PASS, findStatus(""));
        // 非法值告警，避免拼写错误静默回退
        Assert.assertEquals(CompatPreflightCheckItem.StatusEnum.WARN, findStatus("unknown"));
        Assert.assertEquals(CompatPreflightCheckItem.StatusEnum.WARN, findStatus("nodb2"));
    }

    private CompatPreflightCheckItem.StatusEnum findStatus(String mode) {
        ConfigureWrapper configureWrapper = new ConfigureWrapper(false, null);
        configureWrapper.useDefaultEmptyConfig();
        configureWrapper.setMainConfig(ConfigCompatKeyEnum.CKE_COMPAT_NODB_MODE, mode);

        CompatibilityPreflightChecker checker = new CompatibilityPreflightChecker(
                new JavaCG2ConfigureWrapper(false, null), configureWrapper, false);
        for (CompatPreflightCheckItem item : checker.check()) {
            if (ITEM_NAME.equals(item.getItem())) {
                return item.getStatus();
            }
        }
        Assert.fail("未找到体检项 " + ITEM_NAME);
        return null;
    }
}