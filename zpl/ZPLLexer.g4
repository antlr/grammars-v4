/*
ZPL grammar for ANTLR4

ZPL is a parallel array-processing language developed at the University of
Washington in the 1990s (Lawrence Snyder, Bradford Chamberlain and others).
Its concrete syntax is Modula-2-like, extended with "regions" (named,
rectilinear index sets) that scope array statements and with array operators
such as "@" (directional reference), ">>" (flood) and "<<" (reduction).

See zpl/README.md for links to the reference manuals this grammar is based on.
*/
lexer grammar ZPLLexer;

// ---- comments / whitespace ----
LINE_COMMENT  : '--' ~[\r\n]* -> skip;
BLOCK_COMMENT : '/*' .*? '*/' -> skip;
WS            : [ \t\r\n]+ -> skip;

// ---- keywords ----
PROGRAM    : 'program';
CONFIG     : 'config';
VAR        : 'var';
REGION     : 'region';
DIRECTION  : 'direction';
CONSTANT   : 'constant';
TYPE       : 'type';
RECORD     : 'record';
END        : 'end';
PROCEDURE  : 'procedure';
PROTOTYPE  : 'prototype';
EXTERN     : 'extern';
OPAQUE     : 'opaque';
BEGIN      : 'begin';
IF         : 'if';
THEN       : 'then';
ELSIF      : 'elsif';
ELSE       : 'else';
WHILE      : 'while';
DO         : 'do';
FOR        : 'for';
TO         : 'to';
DOWNTO     : 'downto';
BY         : 'by';
REPEAT     : 'repeat';
UNTIL      : 'until';
RETURN     : 'return';
EXIT       : 'exit';
CONTINUE   : 'continue';
HALT       : 'halt';
WRITE      : 'write';
WRITELN    : 'writeln';
READ       : 'read';
WRAP       : 'wrap';
REFLECT    : 'reflect';
WITH       : 'with';
WITHOUT    : 'without';
TRUE       : 'true';
FALSE      : 'false';

INTEGER_T  : 'integer';
UNSIGNED_T : 'unsigned';
CHAR_T     : 'char';
SHORTINT_T : 'shortint';
LONGINT_T  : 'longint';
FLOAT_T    : 'float';
DOUBLE_T   : 'double';
BOOLEAN_T  : 'boolean';
STRING_T   : 'string';

MOD        : 'mod';
BAND       : 'band';
BOR        : 'bor';
BNOT       : 'bnot' | 'complement';
BXOR       : 'bxor' | 'xor';
MIN        : 'min';
MAX        : 'max';

NOT_SYM    : 'not';
AND_SYM    : 'and';
OR_SYM     : 'or';

// ---- operators / punctuation ----
ASSIGNOP     : ':=';
PLUS_ASSIGN  : '+=';
MINUS_ASSIGN : '-=';
STAR_ASSIGN  : '*=';
SLASH_ASSIGN : '/=';
AND_ASSIGN   : '&=';
OR_ASSIGN    : '|=';

LSHIFT : '<<';
RSHIFT : '>>';

DOTDOT : '..';
COLONCOLON : '::';

LE : '<=';
GE : '>=';
NE : '<>';
EQ : '=';
LT : '<';
GT : '>';

PLUS   : '+';
MINUS  : '-';
STAR   : '*';
SLASH  : '/';
CARET  : '^';
AMP    : '&';
PIPE   : '|';
BANG   : '!';
TILDE  : '~';
HASH   : '#';
AT     : '@';

LPAREN : '(';
RPAREN : ')';
LBRACK : '[';
RBRACK : ']';
SEMI   : ';';
COMMA  : ',';
COLON  : ':';
DOT    : '.';

// ---- literals / identifiers ----
FLOAT_LITERAL
    : DIGIT+ '.' DIGIT+ ([eE] [+-]? DIGIT+)?
    | DIGIT+ [eE] [+-]? DIGIT+
    ;

INT_LITERAL : DIGIT+;

STRING_LITERAL : '"' (ESC | ~["\\\r\n])* '"';

fragment ESC : '\\' .;
fragment DIGIT : [0-9];

ID : [a-zA-Z_] [a-zA-Z_0-9]*;
