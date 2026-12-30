import java.util.function.Supplier;

class Expressions {
    int field;
    int[] array = {1, 2};
    int[] other = new int[] {3, 4};

    void update() {
        new Object();
        array[0] = 4;
        this.field = array[1];
        int x = 1;
        ++x;
        x++;
        x--;
        --x;
        Supplier<Expressions> maker = Expressions::new;
        Supplier<Integer> reader = this::read;
        Object value = new int[] {1, 2};
    }

    int read() { return field; }
}
