package test.runbycode.compatibility;

import com.adrninistrator.jacg.compatibility.runner.RunnerJarCompatibilityCheckTriage;
import com.adrninistrator.jacg.dto.compatibility.ReachabilityVerdict;
import org.junit.Assert;
import org.junit.Test;
import org.junit.runner.RunWith;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import test.runbycode.junit.JUnit4ClassRunnerSortMethod;

/**
 * 自动可达性判定的紧凑展示文本映射测试（2026-10-18，compat.auto.deep.dive）
 * 验证ReachabilityVerdict.VERDICT_*常量到人工确认清单列文本的映射与空值处理
 *
 * @author adrninistrator
 * @date 2026/10/19
 */
@RunWith(JUnit4ClassRunnerSortMethod.class)
public class TestAutoReachabilityVerdict {

    private static final Logger logger = LoggerFactory.getLogger(TestAutoReachabilityVerdict.class);

    @Test
    public void testCompactVerdictMapping() {
        Assert.assertEquals("可达(框架入口)→A",
                RunnerJarCompatibilityCheckTriage.genCompactReachabilityVerdict(ReachabilityVerdict.VERDICT_REACHABLE_FRAMEWORK));
        Assert.assertEquals("可达(应用路径)→A/B",
                RunnerJarCompatibilityCheckTriage.genCompactReachabilityVerdict(ReachabilityVerdict.VERDICT_REACHABLE_APP));
        Assert.assertEquals("静态不可达→C",
                RunnerJarCompatibilityCheckTriage.genCompactReachabilityVerdict(ReachabilityVerdict.VERDICT_STATIC_UNREACHABLE));
        Assert.assertEquals("关键注解缺失→A",
                RunnerJarCompatibilityCheckTriage.genCompactReachabilityVerdict(ReachabilityVerdict.VERDICT_KNOWN_IMPACT));
        // 未知值（含INCONCLUSIVE）回落为静态证据不足
        Assert.assertEquals("静态证据不足",
                RunnerJarCompatibilityCheckTriage.genCompactReachabilityVerdict(ReachabilityVerdict.VERDICT_INCONCLUSIVE));
        Assert.assertEquals("静态证据不足",
                RunnerJarCompatibilityCheckTriage.genCompactReachabilityVerdict("UNKNOWN_VERDICT"));
        // null返回空串（清单列允许为空）
        Assert.assertEquals("", RunnerJarCompatibilityCheckTriage.genCompactReachabilityVerdict(null));
        logger.info("自动可达性判定紧凑文本映射验证通过");
    }
}
