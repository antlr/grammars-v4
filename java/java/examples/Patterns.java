import java.util.List;

public class Patterns {
    record Person(String name, int age) {}

    void test(Object obj, List<String> list, boolean flag) {
        if (obj instanceof String) {}
        if (obj instanceof String text) {}
        if (obj instanceof final String text && !text.isEmpty()) {}
        if (!(obj instanceof List<?> l)) {}
        if (list instanceof java.util.ArrayList<String> a && a.isEmpty()) {}
        call(obj instanceof String s, flag);
        if (obj instanceof Person(String name, int age)) {}
        if (obj instanceof Person(String name, _)) {}
        if (obj instanceof Person(_, int _)) {}
        switch (obj) {
            case Person(String name, _) when name.isEmpty() -> {}
            case Integer i when i > 0 -> {}
            default -> {}
        }
        for (var _ : list) {}
        String _ = "";
    }

    void call(boolean a, boolean b) {}
}
