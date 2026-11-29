package test.runbycode.compatibility;

import com.adrninistrator.jacg.compatibility.CompatNoDbModeEnum;
import org.junit.Assert;
import org.junit.Test;

/**
 * 无主库模式枚举解析测试
 *
 * @author adrninistrator
 * @date 2026/11/9
 */
public class TestCompatNoDbModeEnum {

    @Test
    public void $test0Parse() {
        CompatNoDbModeEnum nodb = CompatNoDbModeEnum.parse("nodb");
        Assert.assertTrue(nodb.isUseClassCheckNoDb());
        Assert.assertTrue(nodb.isUseMethodCheckNoDb());
        Assert.assertTrue(nodb.isRetainParse());

        CompatNoDbModeEnum noRetain = CompatNoDbModeEnum.parse("NODB-NO-RETAIN");
        Assert.assertTrue(noRetain.isUseClassCheckNoDb());
        Assert.assertTrue(noRetain.isUseMethodCheckNoDb());
        Assert.assertFalse(noRetain.isRetainParse());

        CompatNoDbModeEnum db = CompatNoDbModeEnum.parse(" db ");
        Assert.assertFalse(db.isUseClassCheckNoDb());
        Assert.assertFalse(db.isUseMethodCheckNoDb());
        Assert.assertFalse(db.isRetainParse());

        // 未配置或无法识别时按默认 nodb
        Assert.assertEquals(CompatNoDbModeEnum.NODB, CompatNoDbModeEnum.parse(null));
        Assert.assertEquals(CompatNoDbModeEnum.NODB, CompatNoDbModeEnum.parse(""));
        Assert.assertEquals(CompatNoDbModeEnum.NODB, CompatNoDbModeEnum.parse("unknown"));

        // parseOrNull：仅用于识别配置值是否合法
        Assert.assertNull(CompatNoDbModeEnum.parseOrNull(null));
        Assert.assertNull(CompatNoDbModeEnum.parseOrNull(" "));
        Assert.assertNull(CompatNoDbModeEnum.parseOrNull("unknown"));
        Assert.assertEquals(CompatNoDbModeEnum.DB, CompatNoDbModeEnum.parseOrNull("DB"));
    }
}