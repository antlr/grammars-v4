aspect TimingAspect {
    pointcut timedMethods(): execution(* com.example.Service.*(..));

    Object around(): timedMethods() {
        long start = System.currentTimeMillis();
        Object result = proceed();
        long elapsed = System.currentTimeMillis() - start;
        return result;
    }
}
