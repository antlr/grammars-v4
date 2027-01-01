public class ExampleCustomException extends Exception {
    public ExampleCustomException(String message) {
        this.setMessage(message);
    }
}
