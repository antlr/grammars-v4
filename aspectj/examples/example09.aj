public aspect ArgsAndThisAspect {
    pointcut setterCalls(Object newValue): call(void set*(*)) && args(newValue);
    pointcut onService(com.example.Service s): this(s) && execution(* *(..));

    before(Object newValue): setterCalls(newValue) {
        System.out.println("setting value to " + newValue);
    }

    before(com.example.Service s): onService(s) {
        System.out.println("inside service " + s);
    }
}
