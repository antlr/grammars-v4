privileged aspect FieldAccessAspect {
    pointcut fieldReads(): get(* com.example.Account.balance);
    pointcut fieldWrites(): set(* com.example.Account.balance);

    before(): fieldWrites() {
        System.out.println("balance is about to change");
    }

    after(): fieldReads() {
        System.out.println("balance was read");
    }
}
