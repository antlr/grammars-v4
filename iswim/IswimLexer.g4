// $antlr-format alignTrailingComments true, columnLimit 150, maxEmptyLinesToKeep 1, reflowComments false, useTab false
// $antlr-format allowShortRulesOnASingleLine true, allowShortBlocksOnASingleLine true, minEmptyLines 0, alignSemicolons ownLine
// $antlr-format alignColons trailing, singleLineOverrulesHangingColon true, alignLexerCommands true, alignLabels true, alignTrailers true

// ISWIM ("If you See What I Mean") was proposed by Peter J. Landin in
// "The Next 700 Programming Languages" (CACM, Vol. 9, No. 3, March 1966,
// pp. 157-166). It was a paper design -- never implemented as a real
// compiler/interpreter by Landin -- so this grammar is a best-effort,
// honestly-documented reconstruction of the "reference ISWIM" concrete
// syntax sketched informally in the paper. See README.md for exactly
// which constructs come straight from the paper's own examples and
// which were reasonably inferred to make a complete, consistent grammar.
//
// The most distinctive feature documented in the paper is the "offside
// rule" (Section 3): "The southeast quadrant that just contains the
// phrase's first symbol must contain the entire phrase, except possibly
// for bracketed subsegments." That is: once a layout phrase starts at
// some column, every further line belonging to it must be indented at
// or to the right of that column; a line that comes back to, or left
// of, that column ends the phrase. This is the direct ancestor of
// Haskell's layout rule. We implement it the same way this repo's
// Python/GDScript-family grammars implement Python's structurally
// identical off-side-descended indentation rule: a custom lexer base
// class tracks an indentation-column stack and synthesizes INDENT /
// DEDENT / NEWLINE tokens, which the parser then uses to delimit a
// "where"/"let" block of simultaneous definitions laid out one per
// line instead of joined with explicit 'and'/';' punctuation.
lexer grammar IswimLexer;

tokens {
    INDENT,
    DEDENT
}

options {
    superClass = IswimLexerBase;
}

// Keywords drawn directly from the paper's own worked examples:
//   "Print a+2b"                       (Section 5, amessage table)
//   "Def x=a+2b where rec"             (Section 5, amessage table)
//   "let x = a+2b; x(x+1)"             (Section 2, "where"-Notation)
//   "x(x+1) where x = a+2b"            (Section 5, amessage table, "beet")
//   "x = a+2b and y = 2a-b"            (Section 5, "simultaneous" adef)
//   "rec f(n) = (n=0) -> 1; n*f(n-1)"  (Section 5, "circular" adef)
PRINT : 'Print';
DEF   : 'Def';
WHERE : 'where';
LET   : 'let';
AND   : 'and';
REC   : 'rec';

LPAREN : '(' {openBrace();};
RPAREN : ')' {closeBrace();};

ARROW : '->';
EQ    : '=';
NE    : '<>';
LE    : '<=';
GE    : '>=';
LT    : '<';
GT    : '>';
PLUS  : '+';
MINUS : '-';
STAR  : '*';
SLASH : '/';
COMMA : ',';
SEMI  : ';';

NUMBER     : [0-9]+ ('.' [0-9]+)?;
IDENTIFIER : [a-zA-Z][a-zA-Z0-9_]*;

// Comments are not described in the paper (it has no fixed hardware
// representation); this is a reasonable, non-paper extension so real
// example files can be annotated, following "--" as used by ISWIM's
// descendants (ML, Haskell).
COMMENT : '--' ~[\r\n]* -> skip;

NEWLINE: ({this.atStartOfInput()}? SPACE | ('\r'? '\n' | '\r') SPACE?) {this.onNewLine();};

WS: [ \t]+ -> skip;

fragment SPACE: [ \t]*;
