class TextBlockEscapes {
    String delimiter = """
        a \""" b
        """;

    String quoteAtTheEnd = """
        a \"""";

    String backslash = """
        a \\""";

    String lineContinuation = """
        a \
        b
        """;
}
