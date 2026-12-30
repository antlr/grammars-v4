/*
Clarion lexer grammar.

Clarion (SoftVelocity, originally Clarion Software/TopSpeed) is a column-sensitive
4GL. This grammar does not track column position (consistent with other
position-independent grammars in this repository, e.g. natural/); instead it
relies on the structural keywords (PROGRAM/MAP/MODULE/END, PROCEDURE/ROUTINE,
CODE, IF/THEN/ELSE/END, LOOP/END, CASE/OF/OROF/END) to delimit structures.

See clarion/README.md for sources and known limitations.
*/
lexer grammar ClarionLexer;

// --- Comments & whitespace ---

LINE_COMMENT: '!' ~[\r\n]* -> channel(HIDDEN);
WS: [ \t\r\n]+ -> channel(HIDDEN);
CONTINUATION: '|' [ \t]* ('\r'? '\n') -> channel(HIDDEN);

// --- Structural keywords ---

PROGRAM:   P R O G R A M;
MEMBER:    M E M B E R;
MAP:       M A P;
MODULE:    M O D U L E;
END:       E N D;
INCLUDE:   I N C L U D E;
ONCE:      O N C E;

PROCEDURE: P R O C E D U R E;
FUNCTION:  F U N C T I O N;
ROUTINE:   R O U T I N E;
RETURN:    R E T U R N;

CODE:      C O D E;
DATA:      D A T A;

IF:        I F;
THEN:      T H E N;
ELSIF:     E L S I F;
ELSE:      E L S E;

LOOP:      L O O P;
WHILE:     W H I L E;
UNTIL:     U N T I L;
TO:        T O;
BY:        B Y;
BREAK:     B R E A K;
CYCLE:     C Y C L E;
DO:        D O;

CASE:      C A S E;
OF:        O F;
OROF:      O R O F;
ACCEPT:    A C C E P T;

AND:       A N D;
OR:        O R;
NOT:       N O T;

TRUE_:     T R U E;
FALSE_:    F A L S E;

// --- Operators & punctuation ---

ASSIGN:    ':=';
DEEP_ASSIGN: ':=:';
EQ:        '=';
NE:        '<>';
LE:        '<=';
GE:        '>=';
LT:        '<';
GT:        '>';

PLUS:      '+';
MINUS:     '-';
STAR:      '*';
POWER:     '**';
SLASH:     '/';
AMP:       '&';
PERCENT:   '%';

LPAREN:    '(';
RPAREN:    ')';
LBRACK:    '[';
RBRACK:    ']';
COMMA:     ',';
DOT:       '.';
QUESTION:  '?';
COLON:     ':';
PIPE:      '|';
AT:        '@';
DOLLAR:    '$';
HASH:      '#';
SEMI:      ';';

// --- Literals ---

STRING_LIT: '\'' ( '\'\'' | ~['\r\n] )* '\'';
PICTURE_LIT: AT [a-zA-Z] [a-zA-Z0-9_.-]*;

fragment DIGIT: [0-9];
NUMBER: DIGIT+ ('.' DIGIT+)?
      | '.' DIGIT+
      ;

LABEL_ID: [a-zA-Z_] [a-zA-Z_0-9]* (':' [a-zA-Z_] [a-zA-Z_0-9]*)+;
ID: [a-zA-Z_][a-zA-Z_0-9]*;
FIELD_ID: '?' [a-zA-Z_][a-zA-Z_0-9]*;

// --- Case-insensitivity helper fragments ---

fragment A: [aA];
fragment B: [bB];
fragment C: [cC];
fragment D: [dD];
fragment E: [eE];
fragment F: [fF];
fragment G: [gG];
fragment H: [hH];
fragment I: [iI];
fragment J: [jJ];
fragment K: [kK];
fragment L: [lL];
fragment M: [mM];
fragment N: [nN];
fragment O: [oO];
fragment P: [pP];
fragment Q: [qQ];
fragment R: [rR];
fragment S: [sS];
fragment T: [tT];
fragment U: [uU];
fragment V: [vV];
fragment W: [wW];
fragment X: [xX];
fragment Y: [yY];
fragment Z: [zZ];
