package test.runbycode.compatibility;

import com.adrninistrator.jacg.compatibility.ProjectClassExpression;
import org.junit.Assert;
import org.junit.Test;

/**
 * 项目类范围表达式“是否有效配置”判断测试
 * <p>
 * 配置文件可能只有注释，此时应与未配置一致，回退到内置结构识别。
 *
 * @author adrninistrator
 * @date 2026/11/9
 */
public class TestProjectClassExpressionConfig {

    @Test
    public void $test0HasEffectiveExpression() {
        // 空
        Assert.assertFalse(ProjectClassExpression.hasEffectiveExpression(null));
        Assert.assertFalse(ProjectClassExpression.hasEffectiveExpression(""));
        Assert.assertFalse(ProjectClassExpression.hasEffectiveExpression(" \r\n\t "));
        // 仅注释
        Assert.assertFalse(ProjectClassExpression.hasEffectiveExpression("# comment"));
        Assert.assertFalse(ProjectClassExpression.hasEffectiveExpression("## comment\n// another comment"));
        Assert.assertFalse(ProjectClassExpression.hasEffectiveExpression("  # indented comment\n  // indented comment"));
        // 有效表达式
        Assert.assertTrue(ProjectClassExpression.hasEffectiveExpression("jar_type == 'J'"));
        Assert.assertTrue(ProjectClassExpression.hasEffectiveExpression("# comment\nstring.startsWith(class_name, 'a.')"));
    }
}