public abstract class ExampleTryCatch {
    public static void process(List<Account> accounts) {
        try {
            insert accounts;
        } catch (DmlException e) {
            System.debug('DML failed: ' + e.getMessage());
        } finally {
            System.debug('done processing');
        }
    }

    public abstract Integer compute(Integer value);
}
