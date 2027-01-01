/*
 * Wolfram Language (Mathematica) lexer -- core notebook/expression syntax.
 *
 * Scope: this grammar covers the structural syntax of the Wolfram Language
 * (numbers, strings, symbols, comments, pattern/blank notation, and the
 * built-in operator set), NOT the thousands of built-in function names.
 * Every built-in name (Plus, Module, If, Integer, Map, ...) is lexed simply
 * as a generic SYMBOL token -- the Wolfram Language itself has no reserved
 * words; "keywords" like Module/If/While/For/Function are ordinary symbols
 * applied via normal function-call syntax (e.g. `If[cond, t, f]`), so they
 * require no special lexer/parser support at all.
 *
 * See wolfram/README.md for the subset covered and deliberate omissions.
 */
lexer grammar WolframLexer;

// ---------------------------------------------------------------------
// Whitespace and comments
// ---------------------------------------------------------------------

WS
    : [ \t\r\n]+ -> skip
    ;

// Wolfram comments nest: (* outer (* inner *) still outer *)
COMMENT
    : '(*' (COMMENT | .)*? '*)' -> skip
    ;

// ---------------------------------------------------------------------
// Literals
// ---------------------------------------------------------------------

fragment DIGIT: [0-9];
fragment DIGITS: DIGIT+;
fragment ALNUM: [0-9a-zA-Z];
fragment EXPONENT: '*^' [+-]? DIGITS;
fragment PRECISION: '`' ([+-]? DIGITS ('.' DIGITS?)? | '.' DIGITS)?;

// Covers: 42, 3.14, .5, 2., 1.5*^10, 16^^FF, 2^^1010.01, 3.14`20
NUMBER
    : DIGITS '^^' ALNUM+ ('.' ALNUM*)? EXPONENT? PRECISION?
    | DIGITS '.' DIGITS? EXPONENT? PRECISION?
    | '.' DIGITS EXPONENT? PRECISION?
    | DIGITS EXPONENT? PRECISION?
    ;

fragment ESC_SEQ: '\\' . ;

STRING
    : '"' (ESC_SEQ | ~["\\])* '"'
    ;

fragment IDENT_START: [a-zA-Z$];
fragment IDENT_PART: [a-zA-Z0-9$];
fragment IDENT_NAME: IDENT_START IDENT_PART*;

// Plain symbol, possibly context-qualified: x, Global`x, System`Plus, `x
SYMBOL
    : '`'? IDENT_NAME ('`' IDENT_NAME)*
    ;

// #, #1, #name, ##, ##2  (Slot / SlotSequence)
SLOTSEQUENCE
    : '##' DIGITS?
    ;

SLOT
    : '#' (DIGITS | IDENT_NAME)?
    ;

// %, %%, %%%, %3  (Out[])
OUT
    : '%' ('%'* | DIGITS)
    ;

// ---------------------------------------------------------------------
// Punctuation / grouping
// ---------------------------------------------------------------------

// Note: Part syntax (expr[[i]]) is NOT lexed as dedicated '[[' / ']]'
// tokens, because that would make the lexer greedily swallow two
// adjacent ordinary ']' characters (e.g. the end of `If[cond, f[x]]`)
// into a single bogus ']]' token. Instead the parser recognizes a pair
// of plain LBRACKET/RBRACKET tokens for Part -- see WolframParser.g4.
LBRACKET:    '[';
RBRACKET:    ']';
LBRACE:      '{';
RBRACE:      '}';
LPAREN:      '(';
RPAREN:      ')';
ASSOCOPEN:   '<|';
ASSOCCLOSE:  '|>';
COMMA:       ',';

// ---------------------------------------------------------------------
// Pattern / blank notation
// ---------------------------------------------------------------------

BLANKNULLSEQUENCE: '___';
BLANKSEQUENCE:     '__';
BLANK:              '_';

REPEATEDNULL: '...';
REPEATED:     '..';

// ---------------------------------------------------------------------
// Assignment / rule / replacement operators
// ---------------------------------------------------------------------

UPSETDELAYED: '^:=';
UPSET:        '^=';
SETDELAYED:   ':=';
UNSET:        '=.';
SET:          '=';

ADDTO:        '+=';
SUBTRACTFROM: '-=';
TIMESBY:      '*=';
DIVIDEBY:     '/=';

RULEDELAYED:  ':>';
RULE:         '->';

REPLACEREPEATED: '//.';
REPLACEALL:       '/.';

CONDITION: '/;';

// ---------------------------------------------------------------------
// Logical / relational operators
// ---------------------------------------------------------------------

SAME:   '===';
UNSAME: '=!=';
EQUAL:      '==';
UNEQUAL:    '!=';
LE: '<=';
GE: '>=';
LT: '<';
GT: '>';

AND: '&&';
OR:  '||';

// ---------------------------------------------------------------------
// Arithmetic / structural operators
// ---------------------------------------------------------------------

INCREMENT: '++';
DECREMENT: '--';

MAPALL:      '//@';
APPLYLEVEL:  '@@@';
APPLY:       '@@';
MAP:         '/@';
POSTFIX:     '//';
AT:          '@';

STRINGJOIN: '<>';

BANG2: '!!';
BANG:  '!';

POWER:  '^';
TIMES:  '*';
DIVIDE: '/';
PLUS:   '+';
MINUS:  '-';
DOT:    '.';

SPAN: ';;';
SEMI: ';';

ALTERNATIVES: '|';
PATTERNTEST:  '?';
COLON:        ':';
FUNCTION:     '&';
