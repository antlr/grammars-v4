import java.util.ArrayList;
import java.util.Comparator;
import java.util.List;

public class Generics<T extends Comparable<T>> {
    private List<T> items = new ArrayList<T>();

    public void add(T item) {
        items.add(item);
    }

    public <U> U identity(U value) {
        return value;
    }

    public static <K, V> void printPair(K key, V value) {
        System.out.println(key + "=" + value);
    }

    public void sortItems(Comparator<? super T> comparator) {
        java.util.Collections.sort(items, comparator);
    }

    public List<? extends Number> getNumbers(List<? extends Number> nums) {
        return nums;
    }
}
