import java.io.ByteArrayInputStream;
import java.io.IOException;
import java.io.InputStream;

public class TryWithResourcesAndStatics {

    private static final int LIMIT;

    static {
        LIMIT = 100;
        System.out.println("static initializer ran");
    }

    private int counter;

    {
        counter = 0;
    }

    public static void main(String[] args) {
        byte[] data = {1, 2, 3};
        try (InputStream in = new ByteArrayInputStream(data)) {
            int b;
            while ((b = in.read()) != -1) {
                System.out.println(b);
            }
        } catch (IOException e) {
            e.printStackTrace();
        } finally {
            System.out.println("done, limit=" + LIMIT);
        }

        TryWithResourcesAndStatics instance = new TryWithResourcesAndStatics();
        System.out.println("counter=" + instance.counter);
    }
}
