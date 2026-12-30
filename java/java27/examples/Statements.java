import java.util.List;

class Statements {
    void run(int n) {
        ;
        assert n >= 0 : n;
        outer: for (int i = 0; i < n; i++) {
            if (i == 1) continue outer;
            if (i == 2) break outer;
        }
        while (n > 0) n--;
        do { n++; } while (n < 2);
        synchronized (this) { n++; }
        switch (n) {
            case 0: n++; break;
            default: n--;
        }
        try { n++; } finally { n--; }
        if (n > 0) for (String s : List.of("x")) { } else { n = 0; }
        if (n > 0) for (int j = 0; j < 1; j++) { } else { n = 0; }
        if (n > 0) while (n < 3) { n++; } else { n = 0; }
        if (n > 0) if (n == 1) { n++; } else { n--; } else { n = 0; }
        if (n > 0) label: { n++; } else { n--; }
        class Local { int value = 1; }
    }

    int value(int n) {
        return switch (n) {
            case 0 -> { yield 1; }
            default -> 2;
        };
    }
}
