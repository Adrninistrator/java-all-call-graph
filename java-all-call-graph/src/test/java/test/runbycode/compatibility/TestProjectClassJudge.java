package test.runbycode.compatibility;

import com.adrninistrator.jacg.compatibility.JarKindEnum;
import com.adrninistrator.jacg.compatibility.ProjectClassExpression;
import com.adrninistrator.jacg.compatibility.ProjectClassJudge;
import com.adrninistrator.jacg.conf.ConfigureWrapper;
import com.adrninistrator.jacg.el.enums.ElAllowedVariableEnum;
import com.adrninistrator.jacg.el.enums.ElConfigEnum;
import com.adrninistrator.jacg.el.manager.ElManager;
import org.junit.Assert;
import org.junit.Test;

/**
 * 项目类/依赖类统一判定测试（2026-11-08）
 * <p>
 * 覆盖 thin jar、war、spring boot、目录、自定义 uber jar、fat jar 与项目类范围表达式。
 *
 * @author adrninistrator
 * @date 2026/11/8
 */
public class TestProjectClassJudge {

    // ---- thin jar / 普通 jar ----
    @Test
    public void $test0NormalJar() {
        Assert.assertEquals(JarKindEnum.APP_JAR,
                ProjectClassJudge.judgeJarKind("J", "D:/app/app.jar", "", null));
        Assert.assertEquals(JarKindEnum.LIB_JAR,
                ProjectClassJudge.judgeJarKind("J", "D:/app/lib/foo.jar", "", null));
        Assert.assertEquals(JarKindEnum.LIB_JAR,
                ProjectClassJudge.judgeJarKind("J", "D:\\app\\lib\\foo.jar", "", null));
    }

    // ---- war ----
    @Test
    public void $test1War() {
        String war = "D:/app/app.war";
        Assert.assertEquals(JarKindEnum.APP_JAR,
                ProjectClassJudge.judgeJarKind("J", war, "", "0001@app.war/WEB-INF/classes/com/example/App.class"));
        Assert.assertEquals(JarKindEnum.LIB_JAR,
                ProjectClassJudge.judgeJarKind("JIJ", war, "WEB-INF/lib/foo.jar", null));
    }

    // ---- spring boot ----
    @Test
    public void $test2SpringBoot() {
        String bootJar = "D:/app/boot.jar";
        Assert.assertEquals(JarKindEnum.APP_JAR,
                ProjectClassJudge.judgeJarKind("J", bootJar, "",
                        "0001@boot.jar/BOOT-INF/classes/com/example/App.class"));
        Assert.assertEquals(JarKindEnum.LIB_JAR,
                ProjectClassJudge.judgeJarKind("JIJ", bootJar, "BOOT-INF/lib/foo.jar", null));
    }

    // ---- 自定义 uber jar：其他内嵌 jar 继承外层判定 ----
    @Test
    public void $test3CustomUberJar() {
        Assert.assertEquals(JarKindEnum.APP_JAR,
                ProjectClassJudge.judgeJarKind("JIJ", "D:/app/uber.jar", "jar/run_jacg.jar", null));
        Assert.assertEquals(JarKindEnum.LIB_JAR,
                ProjectClassJudge.judgeJarKind("JIJ", "D:/app/lib/uber.jar", "jar/run_jacg.jar", null));
    }

    // ---- 目录 / fat jar / 空路径 ----
    @Test
    public void $test4DirFatAndBlank() {
        Assert.assertEquals(JarKindEnum.APP_JAR,
                ProjectClassJudge.judgeJarKind("D", "D:/app/classes", "", null));
        Assert.assertEquals(JarKindEnum.UNKNOWN,
                ProjectClassJudge.judgeJarKind("FJ", "", "", null));
        Assert.assertEquals(JarKindEnum.UNKNOWN,
                ProjectClassJudge.judgeJarKind("J", "", "", null));
    }

    // ---- 项目类范围表达式 ----
    @Test
    public void $test8ProjectClassExpression() throws Exception {
        ConfigureWrapper configureWrapper = new ConfigureWrapper(false, null);
        String expressionText = "string.equalsAny("
                + ElAllowedVariableEnum.EAVE_JCC_PROJECT_OUTER_DIR_NAME.getVariableName() + ", 'apps') || string.startsWith("
                + ElAllowedVariableEnum.EAVE_JCC_PROJECT_CLASS_NAME.getVariableName() + ", 'cn.example.project.')";
        configureWrapper.setElConfigText(ElConfigEnum.ECE_COMPATIBILITY_PROJECT_CLASS_SCOPE, expressionText);
        try (ElManager elManager = new ElManager(configureWrapper, ElConfigEnum.values(),
                "build/test_project_class_scope_el")) {
            ProjectClassExpression expression = new ProjectClassExpression(elManager);
            Assert.assertTrue(expression.isConfigured());

            Assert.assertEquals(Boolean.TRUE, expression.isProjectClass(
                    "J", "D:/app/apps/app.jar", "", null, "cn.example.project.App"));
            Assert.assertEquals(Boolean.TRUE, expression.isProjectClass(
                    "J", "D:/app/lib/foo.jar", "", null, "cn.example.project.App"));
            Assert.assertEquals(Boolean.FALSE, expression.isProjectClass(
                    "J", "D:/app/lib/foo.jar", "", null, "org.foo.Bar"));
        }
    }
}