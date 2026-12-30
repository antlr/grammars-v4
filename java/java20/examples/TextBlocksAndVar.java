import java.util.ArrayList;
import java.util.List;

public class TextBlocksAndVar {

    public static void main(String[] args) {
        var json = "{ \"name\": \"test\", \"value\": 42 }";
        System.out.println(json);

        var names = new ArrayList<String>();
        names.add("alice");
        names.add("bob");

        for (var name : names) {
            var upper = name.toUpperCase();
            System.out.println(upper);
        }

        List<Integer> numbers = List.of(1, 2, 3, 4, 5);
        var total = 0;
        for (var n : numbers) {
            total += n;
        }
        System.out.println("total=" + total);
    }
}
