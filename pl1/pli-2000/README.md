# Experimental ANTLR4 grammar for PLI-2000

`PLI2000.g4` is a combined, target-independent ANTLR4 grammar synthesized from the handwritten parser in `../Compiler Source/PASS1.C`, the token definitions in `TOKENS.H`, and the scanner in `SCANNER.C`. Its start rule is `program`. It describes syntax accepted by the compiler's PL/I subset; it is not a transcription of an ANSI PL/I standard or of the unrelated OS PL/I V2R3 recovered grammar.

The grammar covers procedures, declarations, assignments, references, expressions, conditionals, `DO` and `SELECT` groups, calls, returns, and common file I/O. ANTLR4 4.13.2 generates a Java parser from it without errors or warnings. All 114 `.PL1`/`.pl1`/`.PLI` files used for this check are copied into `examples/` from `../pl1/`; the generated parser reported no syntax errors for 101. This is a corpus smoke test, not a claim of semantic equivalence. Some of the remaining files are empty, fragments, or contain syntax that still needs translation.

The original parser does more than context-free recognition. It handles nonreserved keywords contextually, preprocesses `%INCLUDE` and `%REPLACE`, performs error recovery, builds symbol tables and parse-tree nodes, and applies semantic checks. This grammar approximates keyword use with `name : ID | keyword` and skips `%...;` directives; it does not expand their contents. Expression and declaration forms also need differential testing against the original compiler before this grammar can serve as a replacement. In particular, parsing without an error here does not establish that PLI-2000 would compile the same input.

To regenerate and inspect the parser with ANTLR4:

```sh
antlr4 PLI2000.g4
javac -cp "$ANTLR_JAR" PLI2000*.java
java -cp ".:$ANTLR_JAR" org.antlr.v4.gui.TestRig PLI2000 program examples/LOOP.PL1
```

On Windows, use `;` instead of `:` in the Java classpath. `TestRig` writes syntax errors to standard error; a blank result indicates no syntax errors for that file.

The 13 inputs that still report grammar errors are: Arstruc.pl1, BUG.PL1, COPY_BLK.PL1, DISGUISE.PL1, DUMP_BLK.PL1, ENCRYPT.PL1, ERRLIST.PL1, FATAL.PL1, HDR.PL1, INITTASK.PL1, INITY.PL1, LOCT_BLK.PL1, and ppppp.pl1. Two of these (Arstruc.pl1 and ppppp.pl1) are empty. They remain in `examples/` for future regression testing; `desc.xml` excludes them from the current positive `make test` corpus.
