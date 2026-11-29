package test.callgraph.compatibility.catchfixture.missing;

/**
 * catch 守卫 fixture 中运行时缺失的类：
 * 编译时存在，生成运行时 jar 时故意不打包该 class，使调用方对其的引用成为“被调用类未找到”。
 */
public class MissingTarget {

    public void missingMethod() {
        System.out.println("missing");
    }
}