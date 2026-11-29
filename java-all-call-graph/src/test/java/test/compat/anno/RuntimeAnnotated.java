package test.compat.anno;

@RuntimeAnno("class-level")
public class RuntimeAnnotated {
    @RuntimeAnno("field-level")
    private String value;

    @RuntimeAnno("method-level")
    public void method() {
    }
}