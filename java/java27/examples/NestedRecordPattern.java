record Pair(int first, int second) {}
record Box(Pair pair) {}

class NestedRecordPattern {
    static boolean isPositive(Object value) {
        return value instanceof Box(Pair(int first, _));
    }
}
