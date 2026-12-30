public class InnerAndAnonymous {

    private int value = 10;

    class Inner {
        void show() {
            System.out.println("value = " + value);
        }
    }

    static class StaticNested {
        void show() {
            System.out.println("static nested");
        }
    }

    interface Greeter {
        void greet(String name);
    }

    public void run() {
        Inner inner = new Inner();
        inner.show();

        Greeter greeter = new Greeter() {
            @Override
            public void greet(String name) {
                System.out.println("Hello, " + name);
            }
        };
        greeter.greet("World");

        Runnable r = () -> System.out.println("running");
        r.run();

        Object o = new Object() {
            @Override
            public String toString() {
                return "anonymous object";
            }
        };
        System.out.println(o.toString());
    }

    public static void main(String[] args) {
        new InnerAndAnonymous().run();
    }
}
