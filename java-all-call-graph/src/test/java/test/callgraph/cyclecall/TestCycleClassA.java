package test.callgraph.cyclecall;

/**
 * @author adrninistrator
 * @date 2026/8/7
 * @description: 类级别的循环依赖测试类，与TestCycleClassB相互引用
 */
public class TestCycleClassA {

    private TestCycleClassB testCycleClassB;

    public void testA() {
        testCycleClassB.testB();
    }
}
