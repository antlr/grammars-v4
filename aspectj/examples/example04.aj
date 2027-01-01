public class AnnotationExample {
    @Before("execution(* set*(..))")
    public void beforeAdvice() {
        System.out.println("before");
    }

    @AfterReturning("execution(* get*(..))")
    public void afterReturningAdvice() {
        System.out.println("after returning");
    }
}
