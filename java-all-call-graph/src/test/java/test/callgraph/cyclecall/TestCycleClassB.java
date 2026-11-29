package test.callgraph.cyclecall;

/**
 * @author adrninistrator
 * @date 2026/8/7
 * @description: 类级别的循环依赖测试类，与TestCycleClassA相互引用
 */
public class TestCycleClassB {

    private TestCycleClassA testCycleClassA;

    public void testB() {
        testCycleClassA.testA();
    }
}
