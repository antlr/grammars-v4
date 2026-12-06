@interface Label {
    String value() default "none";
    int[] numbers() default {1, 2};
}

@interface Flag {
    public abstract boolean enabled() default true;
}

enum State implements Runnable {
    @Deprecated START(1) { public void run() { } },
    STOP(2);

    final int code;
    State(int code) { this.code = code; }
    public void run() { }
}

record Names(@Deprecated String first, @Deprecated String... rest) {
    public Names {
        if (first == null) throw new IllegalArgumentException();
    }
}

interface Constants {
    public static final int COUNT = 3;
}
