/*
BSD License

Euphoria grammar for ANTLR4.

Euphoria is a simple, interpreted/procedural programming language first
released in 1993 by Rapid Deployment Software. This grammar targets the
classic Euphoria 3.x dialect (and the compatible, earlier 2.x releases):
`sequence`/`integer`/`atom`/`object` type keywords for variable
declarations, `procedure`/`end procedure`, `function`/`end function`/
`return`, `if`/`elsif`/`else`/`end if`, `while`/`end while`,
`for`/`end for`, sequence literals (`{1,2,3}`) with indexing and slicing,
and `include` for pulling in other source files. It does not cover the
later OpenEuphoria 4.x dialect, which added object-oriented extensions
(namespaces, routine ids as first-class values written differently,
`switch`/`case`, block comments, etc.) on top of this core. See
README.md for sources and scope notes.
*/

lexer grammar EuphoriaLexer;

// ---------------------------------------------------------------------------
// Keywords
// ---------------------------------------------------------------------------

INCLUDE   : 'include';
GLOBAL    : 'global';
LOCAL     : 'local';
CONSTANT  : 'constant';
PROCEDURE : 'procedure';
FUNCTION  : 'function';
END       : 'end';
IF        : 'if';
THEN      : 'then';
ELSIF     : 'elsif';
ELSE      : 'else';
WHILE     : 'while';
DO        : 'do';
FOR       : 'for';
TO        : 'to';
BY        : 'by';
RETURN    : 'return';
EXIT      : 'exit';
AND       : 'and';
OR        : 'or';
NOT       : 'not';
XOR       : 'xor';
SEQUENCE  : 'sequence';
INTEGER   : 'integer';
ATOM      : 'atom';
OBJECT    : 'object';

// ---------------------------------------------------------------------------
// Operators and punctuation
// ---------------------------------------------------------------------------

PLUS    : '+';
MINUS   : '-';
MUL     : '*';
DIV     : '/';
CONCAT  : '&';
ASSIGN  : '=';
NE      : '!=' | '<>';
LE      : '<=';
GE      : '>=';
LT      : '<';
GT      : '>';
LPAREN  : '(';
RPAREN  : ')';
LBRACK  : '[';
RBRACK  : ']';
LBRACE  : '{';
RBRACE  : '}';
COMMA   : ',';
DOTDOT  : '..';
DOT     : '.';

// ---------------------------------------------------------------------------
// Literals
// ---------------------------------------------------------------------------

FLOAT
    : DIGIT+ '.' DIGIT+ EXP?
    | '.' DIGIT+ EXP?
    | DIGIT+ EXP
    ;

INT
    : DIGIT+
    ;

HEXNUM
    : '#' [0-9a-fA-F]+
    ;

STRING
    : '"' (ESC | ~["\\\r\n])* '"'
    ;

CHARLIT
    : '\'' (ESC | ~['\\\r\n]) '\''
    ;

IDENTIFIER
    : [a-zA-Z_] [a-zA-Z_0-9]*
    ;

fragment EXP
    : [eE] [+-]? DIGIT+
    ;

fragment DIGIT
    : [0-9]
    ;

fragment ESC
    : '\\' .
    ;

// ---------------------------------------------------------------------------
// Comments and whitespace
// ---------------------------------------------------------------------------

LINE_COMMENT
    : '--' ~[\r\n]* -> skip
    ;

WS
    : [ \t\r\n]+ -> skip
    ;
