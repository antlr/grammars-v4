import java.util.ArrayList;
import java.util.List;

public interface PrivateInterfaceMethods {

    default void process(List<String> items) {
        validate(items);
        for (String item : items) {
            System.out.println(format(item));
        }
    }

    static PrivateInterfaceMethods create() {
        return new PrivateInterfaceMethods() {
        };
    }

    private void validate(List<String> items) {
        if (items == null) {
            throw new IllegalArgumentException("items must not be null");
        }
    }

    private String format(String item) {
        return "[" + item + "]";
    }

    static void main(String[] args) {
        PrivateInterfaceMethods impl = create();
        List<String> items = new ArrayList<>();
        items.add("a");
        items.add("b");
        impl.process(items);
    }
}
