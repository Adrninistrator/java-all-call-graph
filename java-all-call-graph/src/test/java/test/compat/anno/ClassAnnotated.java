package test.compat.anno;

@ClassAnno("class-level")
public class ClassAnnotated {
    @ClassAnno("field-level")
    private String value;

    @ClassAnno("method-level")
    public void method() {
    }
}