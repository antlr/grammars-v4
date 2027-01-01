/*
DIBOL-8 grammar.

DIBOL (Digital's Business Oriented Language) is DEC's COBOL-like business
data processing language for the PDP-8/PDP-11. This grammar targets the
PDP-8 era implementation ("DIBOL-8") as documented for the COS-300/310
operating systems, where a DIBOL program is written as a sequence of
numbered/labeled statement lines split into a Data section (RECORD field
declarations) followed, after a PROC statement, by a Procedure section
(executable statements).

Built from the DEC "COS 300/310 System Reference Manual" (DEC-08-OCOSA-F-D,
July 1975), Chapter 1 "DIBOL Language" and Appendix I "DIBOL Statement
Summary". See dibol8/README.md for sourcing notes and scope.
*/
grammar Dibol8;

// ---------------------------------------------------------------------
// Parser rules
// ---------------------------------------------------------------------

program
    : line+ EOF
    ;

line
    : (label? stmt)? EOL
    ;

label
    : ID COMMA
    ;

stmt
    : startDecl
    | endDecl
    | procDecl
    | recordDecl
    | fieldDecl
    | acceptStmt
    | callStmt
    | chainStmt
    | displayStmt
    | finiStmt
    | formsStmt
    | gotoStmt
    | ifStmt
    | incrStmt
    | initStmt
    | onErrorStmt
    | readStmt
    | returnStmt
    | stopStmt
    | traceStmt
    | trapStmt
    | writeStmt
    | xmitStmt
    | assignStmt
    ;

// -- Compiler statements -------------------------------------------------

startDecl
    : START (SLASH ID)?
    ;

endDecl
    : END (SLASH ID)?
    ;

procDecl
    : PROC NUMBER? (SLASH ID)?
    ;

// -- Data section ---------------------------------------------------------

recordDecl
    : (RECORD | BLOCK) ID? (COMMA ID)?
    ;

fieldDecl
    : ID? COMMA dataType (COMMA fieldInit)*
    ;

dataType
    : NUMBER? ID
    ;

fieldInit
    : STRING
    | RECLIT
    | sign? NUMBER sign?
    | ID
    ;

sign
    : PLUS
    | MINUS
    ;

// -- Procedure section statements -----------------------------------------

acceptStmt
    : ACCEPT LPAREN variable COMMA variable RPAREN
    ;

callStmt
    : CALL ID
    ;

chainStmt
    : CHAIN expr
    ;

displayStmt
    : DISPLAY LPAREN expr COMMA expr (COMMA dispArg)? RPAREN
    ;

dispArg
    : STRING
    | expr
    ;

finiStmt
    : FINI LPAREN expr RPAREN
    ;

formsStmt
    : FORMS LPAREN expr COMMA expr RPAREN
    ;

gotoStmt
    : GO TO LPAREN ID (COMMA ID)* RPAREN COMMA expr
    | GO TO ID
    ;

ifStmt
    : IF LPAREN expr relop expr RPAREN controlledStmt
    ;

relop
    : EQ
    | NE
    | LT
    | LE
    | GT
    | GE
    ;

controlledStmt
    : gotoStmt
    | callStmt
    | returnStmt
    | onErrorStmt
    | stopStmt
    | traceStmt
    ;

incrStmt
    : INCR ID (LPAREN expr (COMMA expr)? RPAREN)?
    ;

initStmt
    : INIT LPAREN expr COMMA ID (COMMA initArg)? (COMMA expr)? RPAREN
    ;

initArg
    : STRING
    | RECLIT
    | ID
    ;

onErrorStmt
    : ON ERROR ID
    ;

readStmt
    : READ LPAREN expr COMMA ID COMMA expr RPAREN
    ;

returnStmt
    : RETURN
    ;

stopStmt
    : STOP
    ;

traceStmt
    : TRACE
    | NO TRACE
    ;

trapStmt
    : TRAP ID
    ;

writeStmt
    : WRITE LPAREN expr COMMA ID COMMA expr RPAREN
    ;

xmitStmt
    : XMIT LPAREN expr COMMA xmitArg (COMMA ID)? RPAREN
    ;

xmitArg
    : variable
    | STRING
    | RECLIT
    ;

assignStmt
    : variable EQUALS (expr (COMMA expr)?)?
    ;

// -- Expressions ------------------------------------------------------

variable
    : ID (LPAREN expr (COMMA expr)? RPAREN)?
    ;

expr
    : LPAREN expr RPAREN
    | (PLUS | MINUS | HASH) expr
    | expr HASH expr
    | expr (STAR | SLASH) expr
    | expr (PLUS | MINUS) expr
    | variable
    | NUMBER
    | STRING
    | RECLIT
    ;

// ---------------------------------------------------------------------
// Lexer rules
// ---------------------------------------------------------------------

ACCEPT  : 'ACCEPT' ;
CALL    : 'CALL' ;
CHAIN   : 'CHAIN' ;
DISPLAY : 'DISPLAY' ;
END     : 'END' ;
ERROR   : 'ERROR' ;
FINI    : 'FINI' ;
FORMS   : 'FORMS' ;
GO      : 'GO' ;
TO      : 'TO' ;
IF      : 'IF' ;
INCR    : 'INCR' ;
INIT    : 'INIT' ;
NO      : 'NO' ;
ON      : 'ON' ;
PROC    : 'PROC' ;
READ    : 'READ' ;
RECORD  : 'RECORD' ;
BLOCK   : 'BLOCK' ;
RETURN  : 'RETURN' ;
START   : 'START' ;
STOP    : 'STOP' ;
TRACE   : 'TRACE' ;
TRAP    : 'TRAP' ;
WRITE   : 'WRITE' ;
XMIT    : 'XMIT' ;

EQ : '.EQ.' ;
NE : '.NE.' ;
LT : '.LT.' ;
LE : '.LE.' ;
GT : '.GT.' ;
GE : '.GE.' ;

LPAREN  : '(' ;
RPAREN  : ')' ;
COMMA   : ',' ;
EQUALS  : '=' ;
PLUS    : '+' ;
MINUS   : '-' ;
STAR    : '*' ;
SLASH   : '/' ;
HASH    : '#' ;

STRING
    : '\'' ~['\r\n]* '\''
    ;

// RECORD literal: begins with a double quote, ends with a single quote.
RECLIT
    : '"' ~['\r\n]* '\''
    ;

NUMBER
    : [0-9]+
    ;

ID
    : [A-Za-z] [A-Za-z0-9]*
    ;

COMMENT
    : ';' ~[\r\n]* -> channel(HIDDEN)
    ;

WS
    : [ \t]+ -> skip
    ;

EOL
    : [\r\n]+
    ;
