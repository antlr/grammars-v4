aspect ControlFlowAspect {
    pointcut inTransaction(): cflow(execution(* com.example.Service.transact(..)));
    pointcut dbCalls(): call(* com.example.Database.*(..)) && inTransaction();

    before(): dbCalls() {
        System.out.println("db call inside a transaction");
    }
}
