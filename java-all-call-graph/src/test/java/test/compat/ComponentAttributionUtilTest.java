package test.compat;

import com.adrninistrator.jacg.compatibility.ComponentAttributionUtil;
import com.adrninistrator.jacg.compatibility.JarKindEnum;
import org.junit.Assert;
import org.junit.Test;

import java.util.Arrays;
import java.util.Collections;

/**
 * T7 组件归属与包前缀边界测试（2026-10-24）
 */
public class ComponentAttributionUtilTest {

    @Test
    public void testPrefixBoundary() {
        Assert.assertTrue(ComponentAttributionUtil.isUnderProjectPrefix("cn.example.foo.Bar", "cn.example"));
        Assert.assertTrue(ComponentAttributionUtil.isUnderProjectPrefix("cn.example.foo.Bar", "cn.example."));
        Assert.assertTrue(ComponentAttributionUtil.isUnderProjectPrefix("cn.example", "cn.example"));
        Assert.assertFalse(ComponentAttributionUtil.isUnderProjectPrefix("cn.exampleevil.Bar", "cn.example"));
        Assert.assertFalse(ComponentAttributionUtil.isUnderProjectPrefix("org.apache.commons.X", "cn.example"));
    }

    @Test
    public void testComponentKind() {
        Assert.assertEquals(ComponentAttributionUtil.COMPONENT_APP,
                ComponentAttributionUtil.genComponentKind(JarKindEnum.APP_JAR, "cn.example.foo.Bar", Collections.singletonList("cn.example.")));
        Assert.assertEquals(ComponentAttributionUtil.COMPONENT_INTERNAL_ORG,
                ComponentAttributionUtil.genComponentKind(JarKindEnum.LIB_JAR, "cn.example.foo.Bar", Collections.singletonList("cn.example.")));
        Assert.assertEquals(ComponentAttributionUtil.COMPONENT_THIRD_PARTY,
                ComponentAttributionUtil.genComponentKind(JarKindEnum.LIB_JAR, "org.apache.commons.X", Arrays.asList("cn.example.")));
        Assert.assertEquals(ComponentAttributionUtil.COMPONENT_UNKNOWN,
                ComponentAttributionUtil.genComponentKind(JarKindEnum.UNKNOWN, "cn.example.foo.Bar", Arrays.asList("cn.example.")));
    }
}