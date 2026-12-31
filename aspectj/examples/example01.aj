public aspect LoggingAspect {
    pointcut loggedMethods(): execution(public * *(..));

    before(): loggedMethods() {
        System.out.println("Entering method");
    }

    after() returning: loggedMethods() {
        System.out.println("Exiting method");
    }
}
