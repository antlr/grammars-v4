aspect ExceptionHandlingAspect {
    pointcut riskyCalls(): call(* com.example.Service.*(..)) && !within(ExceptionHandlingAspect);

    after() throwing(Exception e): riskyCalls() {
        System.out.println("caught " + e.getMessage());
    }

    Object around() throws Exception: riskyCalls() {
        try {
            return proceed();
        } catch (Exception e) {
            throw e;
        }
    }
}
