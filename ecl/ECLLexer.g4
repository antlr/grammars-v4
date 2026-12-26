lexer grammar ECLLexer;

WS: [ \t\r\n\f]+ -> skip;

// --- Reserved words --------------------------------------------------------
// The 47 syntactically reserved identifiers from Appendix D of the ECL
// Programmer's Manual (Harvard CRCT, September 1972), plus GOTO - see the
// README for why GOTO is included even though it is not in that appendix.
ALLOC: 'ALLOC';
ARITH: 'ARITH';
ATOM: 'ATOM';
BASIC: 'BASIC';
BEGIN: 'BEGIN';
BOOL: 'BOOL';
BY: 'BY';
BYVAL: 'BYVAL';
CHAR: 'CHAR';
CONST: 'CONST';
DDB: 'DDB';
DECL: 'DECL';
DO: 'DO';
DTPR: 'DTPR';
END: 'END';
EXPR: 'EXPR';
FALSE_: 'FALSE';
FOR: 'FOR';
FORM: 'FORM';
FROM: 'FROM';
GENERIC: 'GENERIC';
INT: 'INT';
LIKE: 'LIKE';
LISTED: 'LISTED';
MODE: 'MODE';
NIL: 'NIL';
OF: 'OF';
PORT: 'PORT';
PROC: 'PROC';
REAL: 'REAL';
REF: 'REF';
ROUTINE: 'ROUTINE';
SEQ: 'SEQ';
SHARED: 'SHARED';
SIZE: 'SIZE';
STRING: 'STRING';
STRUCT: 'STRUCT';
SYMBOL: 'SYMBOL';
THUNK: 'THUNK';
TILL: 'TILL';
TO: 'TO';
TRUE_: 'TRUE';
UNEVAL: 'UNEVAL';
VECTOR: 'VECTOR';
WHILE: 'WHILE';
LTHUNK: 'LTHUNK';
GOTO: 'GOTO';

// --- Built-in named operators ----------------------------------------------
// AND, OR, NOT, GT, GE, LE, LT are, in the real system, ordinary identifiers
// bound (like any user operator) to built-in PREFIX/INFIX procedures rather
// than true reserved syntax words - see the README for why this grammar
// fixes them as keywords instead of modeling that rebindability.
AND: 'AND';
OR: 'OR';
NOT: 'NOT';
GT: 'GT';
GE: 'GE';
LE: 'LE';
LT: 'LT';

// "IE" is the lettered spelling of the comment/identity operator (section
// 2.14); like AND/OR/NOT/GT/GE/LE/LT above, it is not a reserved word in
// Appendix D but is fixed here as a keyword rather than modeled as a
// rebindable identifier - see README.
IE_: 'IE';

// --- Punctuation and symbolic operators, longest first ----------------------
BEGINB: '[)';
ENDB: '(]';
ASSIGN: '<-';
NASSIGN: '<=';
EXITARROW: '=>';
COLONCOLON: '::';
STARSLASH: '*/';
SLASHSTAR: '/*';
LPAREN: '(';
RPAREN: ')';
LBRACK: '[';
RBRACK: ']';
COMMA: ',';
SEMI: ';';
COLON: ':';
DOLLAR: '$';
DOT: '.';
PLUS: '+';
MINUS: '-';
STAR: '*';
SLASH: '/';
EQ: '=';

// --- Literals ----------------------------------------------------------------
// Integer and real constants (section 2.2). A real literal needs at least one
// fractional digit after the radix point for the same reason as the bare-dot
// case this session already resolved for other grammars: without that digit,
// "radix-point dot" and "selection dot" (b.field) become impossible to tell
// apart lexically in some inputs. There is no evidence in the parts of the
// manual read for this grammar that EL1 allows a bare trailing radix point
// anyway, so this is not known to drop any real syntax.
INT_LIT: DIGIT+;
REAL_LIT: DIGIT+ '.' DIGIT+ EXP? | DIGIT+ EXP;
fragment EXP: 'E' [+-]? DIGIT+;
fragment DIGIT: [0-9];

// A character constant: '%' followed by any single character (section 2.2).
CHAR_LIT: '%' . ;

// A symbol constant: double-quoted, with '%' escaping an embedded '"' or '%'.
SYMBOL_LIT: '"' (ESCAPE1 | ~["%])* '"';
fragment ESCAPE1: '%' . ;

// A string constant: single-quoted, with the same '%' escaping convention.
STRING_LIT: '\'' (ESCAPE2 | ~['%])* '\'';
fragment ESCAPE2: '%' . ;

// Identifiers: a letter followed by letters, digits, or underscores. The
// manual's own text (as OCR'd from a 1972 scan) describes this character as
// rendered "<-\" or similar; that is almost certainly the pre-1967 ASCII
// glyph for underscore (which early ASCII placed where "_" sits today,
// commonly scanned/transcribed as a left arrow), so this grammar uses the
// modern underscore - see the README.
ID: [A-Za-z] [A-Za-z0-9_]*;
