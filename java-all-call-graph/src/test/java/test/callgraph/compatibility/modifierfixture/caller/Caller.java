package test.callgraph.compatibility.modifierfixture.caller;

import test.callgraph.compatibility.modifierfixture.target.Target;

/**
 * 修饰符不一致 fixture 的调用方：
 * 与 Target 不在同一个包，调用 public 实例方法（VIR）与 public 静态方法（STA）。
 * 测试中会替换 Target.class 的修饰符，使调用与运行时方法定义不一致。
 */
public class Caller {

    public void callInstance() {
        new Target().publicInstanceMethod();
    }

    public void callStatic() {
        Target.publicStaticMethod();
    }
}