package test.compat.anno;

public class ParamAnnotated {
    public void method(@RuntimeAnno("param-level") String value) {
    }
}