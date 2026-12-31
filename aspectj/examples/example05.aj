aspect PerSingletonAspect pertarget(execution(* com.example.Service.*(..))) {
    pointcut serviceCalls(): execution(* com.example.Service.*(..));

    before(): serviceCalls() {
        System.out.println("calling service");
    }
}
