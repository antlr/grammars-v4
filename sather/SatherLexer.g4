/*
BSD License

Lexer grammar for Sather, the Eiffel-derived object-oriented language
designed at the International Computer Science Institute (ICSI), UC
Berkeley, first released in 1990/1991.

Sather supports multiple inheritance (via per-feature "include" clauses
naming one or more supertypes), parameterized ("generic") classes written
with a "{...}" parameter list after the class name, and iterator features
(ordinary features whose name may end in "!", called with the "!" suffix,
e.g. "1.upto!(10)"), which this grammar treats uniformly as identifiers
that may end in "!" rather than as a separate lexical category.

Entry rule for the parser: program
*/

lexer grammar SatherLexer;

// ---------------------------------------------------------------------
// Keywords
// ---------------------------------------------------------------------

CLASS       : 'class';
ABSTRACT    : 'abstract';
VALUE       : 'value';
PARTIAL     : 'partial';
IS          : 'is';
END         : 'end';
ATTR        : 'attr';
CONST       : 'const';
SHARED      : 'shared';
INCLUDE     : 'include';
PRIVATE     : 'private';
IF          : 'if';
THEN        : 'then';
ELSE        : 'else';
ELSIF       : 'elsif';
LOOP        : 'loop';
RETURN      : 'return';
YIELD       : 'yield';
NEW         : 'new';
SELF        : 'self';
VOID        : 'void';
TRUE_       : 'true';
FALSE_      : 'false';
AND         : 'and';
OR          : 'or';
NOT         : 'not';
ITER        : 'ITER';
SAME        : 'SAME';
PRE         : 'pre';
POST        : 'post';

// ---------------------------------------------------------------------
// Literals
// ---------------------------------------------------------------------

FLOAT_LIT
    : [0-9]+ '.' [0-9]+ ([eE] [+-]? [0-9]+)?
    | [0-9]+ [eE] [+-]? [0-9]+
    ;

INT_LIT
    : [0-9]+
    ;

CHAR_LIT
    : '\'' ( '\\' . | ~['\\] ) '\''
    ;

STRING_LIT
    : '"' ( '\\' . | ~["\\] )* '"'
    ;

// ---------------------------------------------------------------------
// Identifiers
//
// A Sather identifier may end in "!" -- used for iterator feature names
// both at their definition and at their call site (e.g. "upto!",
// "while!", "break!", "quit!"). Abstract ("$"-prefixed) type names are
// handled in the parser as DOLLAR IDENTIFIER rather than here.
// ---------------------------------------------------------------------

IDENTIFIER
    : [a-zA-Z_][a-zA-Z0-9_]* '!'?
    ;

// ---------------------------------------------------------------------
// Operators and punctuation
// ---------------------------------------------------------------------

ASSIGN  : ':=';
LE      : '<=';
GE      : '>=';
NE      : '/=';
EQ      : '=';
LT      : '<';
GT      : '>';
PLUS    : '+';
MINUS   : '-';
STAR    : '*';
SLASH   : '/';
LPAREN  : '(';
RPAREN  : ')';
LBRACE  : '{';
RBRACE  : '}';
LBRACK  : '[';
RBRACK  : ']';
COMMA   : ',';
COLON   : ':';
SEMI    : ';';
DOT     : '.';
DOLLAR  : '$';
BAR     : '|';
CARET   : '^';

// ---------------------------------------------------------------------
// Whitespace and comments
// ---------------------------------------------------------------------

LINE_COMMENT
    : '--' ~[\r\n]* -> skip
    ;

WS
    : [ \t\r\n]+ -> skip
    ;
