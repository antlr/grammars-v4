class RecordPatternVar {
    record Pair(Object first, Object second) {}

    void test(Object o) {
        if (o instanceof Pair(var a, final var b)) {}
        if (o instanceof Pair(Pair(var a, var b), String c)) {}
        switch (o) {
            case Pair(var a, Integer b) -> {}
            default -> {}
        }
    }
}
