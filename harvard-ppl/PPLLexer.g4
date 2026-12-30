lexer grammar PPLLexer;

// Keywords (section 2.9-2.11, 3.2, 3.4; Appendix G's BNF). TRUE/FALSE are
// ordinary predefined variables, not keywords (section 2.6), so they are
// not listed here.
FOR: F O R;
DO: D O;
DOTHRU: D O T H R U;
WHILE: W H I L E;
UNTIL: U N T I L;
REPEAT: R E P E A T;
IF: I F;
THEN: T H E N;
ELSE: E L S E;
GOTO: G O T O;
RETURN: R E T U R N;

fragment A: [aA];
fragment B: [bB];
fragment C: [cC];
fragment D: [dD];
fragment E: [eE];
fragment F: [fF];
fragment G: [gG];
fragment H: [hH];
fragment I: [iI];
fragment L: [lL];
fragment N: [nN];
fragment O: [oO];
fragment P: [pP];
fragment R: [rR];
fragment S: [sS];
fragment T: [tT];
fragment U: [uU];
fragment W: [wW];

LPAREN: '(';
RPAREN: ')';
LBRACK: '[';
RBRACK: ']';
COMMA: ',';
SEMI: ';';
COLONCOLON: '::';
COLON: ':';
ARROW: '=>';
PERCENT: '%';
DOLLAR: '$';

// Section 6.2's table: unary +/- tightest, then '^' (power, right-assoc),
// then * /, then binary + -, then comparisons, then logical & !, then
// assignment (right-assoc), loosest of all. See README for the '^'
// spelling of the power operator (rendered ambiguously in the scanned
// manual) and '_' for assignment (the manual itself documents both a
// left-arrow and an underline/underscore rendering on different
// terminals - section 2.5).
PLUS: '+';
MINUS: '-';
STAR: '*';
SLASH: '/';
CARET: '^';
LE: '<=';
GE: '>=';
NE: '#';
LT: '<';
GT: '>';
EQ: '=';
AMP: '&';
BANG: '!';
ASSIGN: '_';

// Section 2.6: CHAR is a single quote followed by one character; STRING is
// double-quote delimited, with an embedded double quote written as two
// adjacent double quotes (section 2.6).
CHAR: '\'' . ;
STRING: '"' ('""' | ~["\r\n])* '"';

// Section 2.4: INT is digits with no decimal point; REAL has a decimal
// point, or an E-exponent; DBL has a D-exponent, or more significant
// digits than REAL can hold (a semantic distinction this lexer does not
// attempt - every such literal is just NUMBER here, see README).
fragment DIGIT: [0-9];
NUMBER: (DIGIT+ ('.' DIGIT*)? | '.' DIGIT+) ([EeDd] [+-]? DIGIT+)?;

// Section 2.5: an identifier is letters, digits, and/or periods, starting
// with a letter. This lexer does not enforce "not ending with a period"
// or "no two adjacent periods" - see README.
SYMBOL: [a-zA-Z] [a-zA-Z0-9.]*;

// Section 3.6: a comment is introduced by three periods and runs to the
// end of the statement; the manual itself warns that the first period
// must not be adjacent to a digit, or it is read as a decimal point
// instead (so e.g. "3..." does not work as "3" followed by a comment).
COMMENT: '...' ~[\r\n]* -> skip;

// Section 3.7's Line-Feed continuation (as opposed to the Return key,
// which ends a statement) is not modeled - see README.
NEWLINE: '\r'? '\n';
WS: [ \t]+ -> skip;
