import java.util.Comparator;
import java.util.ArrayList;
import java.util.List;

public class DiamondAnonymousAndUnderscore {

    interface Visitor<T> {
        void visit(T value);
    }

    public static void main(String[] args) {
        // diamond operator with anonymous classes (allowed since Java 9)
        Visitor<String> visitor = new Visitor<>() {
            @Override
            public void visit(String value) {
                System.out.println("visiting " + value);
            }
        };
        visitor.visit("hello");

        Comparator<Integer> cmp = new Comparator<>() {
            @Override
            public int compare(Integer a, Integer b) {
                return a - b;
            }
        };

        List<Integer> numbers = new ArrayList<>();
        numbers.add(3);
        numbers.add(1);
        numbers.add(2);
        numbers.sort(cmp);

        long total = 0;
        for (int i = 0, _unused = 0; i < numbers.size(); i++) {
            total += numbers.get(i);
        }
        System.out.println("total=" + total);

        int million = 1_000_000;
        System.out.println(million);
    }
}
