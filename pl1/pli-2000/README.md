# PLI-2000

`PLI2000.g4` is a combined, target-independent ANTLR4 grammar synthesized from
the handwritten parser in https://github.com/Steadsoft/PLI-2000. The parser source code
is in `PASS1.C`, token definitions in `TOKENS.H`, and the scanner
in `SCANNER.C`.
It describes syntax accepted by the compiler's PL/I subset;
it is not a transcription of an ANSI PL/I standard.

The grammar covers procedures, declarations, assignments, references, expressions,
conditionals, `DO` and `SELECT` groups, calls, returns, and common file I/O.
ANTLR4 4.13.2 generates a Java parser from it without errors or warnings.

The original parser does more than context-free recognition.
It handles nonreserved keywords contextually, preprocesses
`%INCLUDE` and `%REPLACE`, performs error recovery, builds symbol
tables and parse-tree nodes, and applies semantic checks. This
grammar approximates keyword use with `name : ID | keyword` and
skips `%...;` directives; it does not expand their contents. Expression
and declaration forms also need differential testing against the
original compiler before this grammar can serve as a replacement.
In particular, parsing without an error here does not establish
that PLI-2000 would compile the same input.

The 13 inputs that still report grammar errors are: Arstruc.pl1,
BUG.PL1, COPY_BLK.PL1, DISGUISE.PL1, DUMP_BLK.PL1, ENCRYPT.PL1,
ERRLIST.PL1, FATAL.PL1, HDR.PL1, INITTASK.PL1, INITY.PL1,
LOCT_BLK.PL1, and ppppp.pl1. Two of these (Arstruc.pl1 and ppppp.pl1)
are empty.
