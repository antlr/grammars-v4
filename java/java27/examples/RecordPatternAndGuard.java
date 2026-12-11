record Point(int x, int y) {}

class RecordPatternAndGuard {
    static int classify(Object value) {
        return switch (value) {
            case Point(int x, int y) when x > 0 -> x + y;
            case Point(_, _) -> 0;
            case null, default -> -1;
        };
    }
}
