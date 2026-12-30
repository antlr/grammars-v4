# Java 27 grammar

This ANTLR4 grammar follows [Chapter 19, Syntax, of the Java SE 27 Language Specification](https://docs.oracle.com/javase/specs/jls/se27/html/jls-19.html). It is based on the [Java 20 grammar](../java20/README.md). The lexer follows the lexical rules in [Chapter 3](https://docs.oracle.com/javase/specs/jls/se27/html/jls-3.html).

The Java 27 changes include compact compilation units, module imports, statements before explicit constructor invocations, switch patterns and guards, record patterns, and unnamed lambda parameters. The grammar retains the Java 20 grammar's ANTLR4 refactorings where the JLS notation uses left recursion or contextual restrictions that ANTLR4 cannot express directly.

`start_` is the EOF-terminated entry rule. The `examples/` directory contains positive cases for the added syntax, inherited Java 20 examples, and one expected negative case (`Foo4391.java`). Run `trgen -t CSharp` here, then build and test the generated application to check the examples.

This is a syntax grammar. It does not check type rules or other semantic constraints imposed by the JLS.

## License

MIT
