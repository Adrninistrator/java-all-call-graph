package test.callgraph.compatibility.modifierfixture.target;

/**
 * 修饰符不一致 fixture 的被调用类。
 * <p>
 * 编译期：public 实例方法 / public 静态方法；
 * 运行时 jar 中会由测试用 BCEL 修改 access_flags（private/protected/default/static），
 * 用于验证兼容性检查的可见性/static 规则以及“逐行可见性预评估”的覆盖。
 */
public class Target {

    public void publicInstanceMethod() {
        System.out.println("instance");
    }

    public static void publicStaticMethod() {
        System.out.println("static");
    }
}