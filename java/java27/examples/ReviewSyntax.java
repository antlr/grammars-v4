import java.util.ArrayList;
import java.util.List;
import java.util.function.Function;

class ReviewSyntax {
    int _ = 1;
    char space = '\s';
    String otherSpace = "\s";
    String block = """
        hello
        world \s
        """;

    void receiverOnly(ReviewSyntax this) {}

    void checks(Object value) {
        List<String> items = new ArrayList< /* comment */ >();
        Function<Integer, Integer> ignored = (Integer _) -> 1;
        if (value instanceof String _) {}
        try {
            throw new Exception();
        } catch (Exception _) {}
    }
}

class ReviewOuter {
    class Inner {
        Inner(ReviewOuter ReviewOuter.this) {}
    }
}
