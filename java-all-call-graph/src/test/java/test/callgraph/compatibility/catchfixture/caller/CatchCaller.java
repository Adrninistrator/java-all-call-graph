package test.callgraph.compatibility.catchfixture.caller;

import test.callgraph.compatibility.catchfixture.missing.MissingTarget;

/**
 * catch 守卫 fixture 的调用方：
 * 1. 缺失类调用位于 catch(ClassNotFoundException/NoClassDefFoundError/LinkageError) 的 try 块内 → 应标注“疑似被守护”；
 * 2. catch(Exception) 内、try 外 → 不应标注。
 * 运行时 jar 只包含本类，MissingTarget 缺失，用于验证 b.1 的 catch 守卫标注。
 */
public class CatchCaller {

    public void callInCatchCnfe() {
        try {
            Class.forName("no.such.ClassName");
            new MissingTarget().missingMethod();
        } catch (ClassNotFoundException e) {
            System.out.println("cnfe");
        }
    }

    public void callInCatchNoClassDefFound() {
        try {
            new MissingTarget().missingMethod();
        } catch (NoClassDefFoundError e) {
            System.out.println("ncdfe");
        }
    }

    public void callInCatchLinkage() {
        try {
            new MissingTarget().missingMethod();
        } catch (LinkageError e) {
            System.out.println("linkage");
        }
    }

    public void callInCatchException() {
        try {
            new MissingTarget().missingMethod();
        } catch (Exception e) {
            System.out.println("exception");
        }
    }

    public void callOutside() {
        new MissingTarget().missingMethod();
    }
}