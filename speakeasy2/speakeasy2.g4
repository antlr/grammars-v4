/*
 * SPEAKEASY-2 grammar.
 *
 * SPEAKEASY is an interactive, array/matrix-oriented numerical computing
 * language developed at Argonne National Laboratory starting in the late
 * 1960s. This grammar covers both of its operating styles:
 *
 *   - "manual mode": a sequence of top-level, interactively-typed
 *     statements (assignments, IF, WHERE, commands, bare-name "print",
 *     etc.), one or more per physical line, separated by ';' when more
 *     than one appears on a line.
 *   - "program mode": a PROGRAM name ... END block containing a sequence
 *     of numbered/labeled statements (GO TO, FOR/ENDLOOP, RETURN,
 *     CONTINUE, etc.) that is defined once and invoked later with
 *     EXECUTE name.
 *
 * Built from "A Guide to TSO Speakeasy" (Cohen, Fink, Serduke, Kriloff;
 * ANL-75-44, Argonne National Laboratory, 1975) -- see README.md and
 * docs/anl-75-44-tso-speakeasy.pdf.
 */
grammar speakeasy2;

session
    : eol* line* EOF
    ;

// A physical line of input: one or more statements separated by ';'
// (per the manual's note on "statements entered on the same line"),
// optionally preceded by a statement label, followed by an end-of-line.
line
    : lineNumber? label? statement (SEMI statement)* eol
    ;

lineNumber
    : NUMBER
    ;

label
    : IDENT COLON
    ;

statement
    : programStatement
    | ifStatement
    | whereStatement
    | forStatement
    | endloopStatement
    | gotoStatement
    | returnStatement
    | continueStatement
    | executeStatement
    | autoprintStatement
    | endautoprintStatement
    | namesStatement
    | freeStatement
    | printStatement
    | tabulateStatement
    | assignmentStatement
    | endStatement
    | expressionStatement
    |
    ;

// PROGRAM name ... END block: a named, saved sequence of program-mode
// statements, defined once and invoked later with EXECUTE.
programStatement
    : PROGRAM IDENT
    ;

endStatement
    : END
    ;

// IF (expr) STATEMENT -- wraps any other statement, manual or program
// mode (e.g. IF (X.GT.3) Y=Y+1, or IF(X.GT.Y) GO TO A).
ifStatement
    : IF LPAREN expression RPAREN statement
    ;

// WHERE (logical-expr) assignment-statement -- masked array assignment.
whereStatement
    : WHERE LPAREN expression RPAREN assignmentStatement
    ;

// FOR N=START,STOP[,INCREMENT] ... ENDLOOP N
forStatement
    : FOR IDENT ASSIGN expression COMMA expression (COMMA expression)?
    ;

endloopStatement
    : ENDLOOP IDENT
    ;

gotoStatement
    : GO TO IDENT
    ;

returnStatement
    : RETURN
    ;

continueStatement
    : CONTINUE
    ;

executeStatement
    : EXECUTE IDENT
    ;

autoprintStatement
    : AUTOPRINT
    ;

endautoprintStatement
    : ENDAUTOPRINT
    ;

namesStatement
    : NAMES
    ;

freeStatement
    : FREE IDENT (COMMA IDENT)*
    ;

printStatement
    : PRINT expression (COMMA expression)*
    ;

// TABULATE expr, expr, ... -- command-style statement, no parens.
tabulateStatement
    : TABULATE expression (COMMA expression)*
    ;

assignmentStatement
    : IDENT (LPAREN expression (COMMA expression)* RPAREN)? ASSIGN expression
    ;

// A bare expression statement: either a function/command call used for
// its side effect, or a bare variable name typed alone to print its
// current value ("implicit print").
expressionStatement
    : expression
    ;

expression
    : <assoc=right> expression POWER expression          # powerExpr
    | (PLUS | MINUS) expression                          # unaryExpr
    | expression (STAR | SLASH) expression               # mulDivExpr
    | expression (PLUS | MINUS) expression               # addSubExpr
    | expression relop expression                        # relExpr
    | NOT expression                                      # notExpr
    | expression AND expression                          # andExpr
    | expression OR expression                            # orExpr
    | IDENT LPAREN (expression (COMMA expression)*)? COLON expression (COMMA expression)* RPAREN  # arrayConstructExpr
    | IDENT LPAREN (expression (COMMA expression)*)? RPAREN  # callExpr
    | LPAREN expression RPAREN                            # parenExpr
    | NUMBER                                               # numberExpr
    | IDENT                                                # identExpr
    ;

relop
    : GT | LT | EQ | NE | LE | GE
    ;

// ---------------- Lexer ----------------

PROGRAM     : [Pp][Rr][Oo][Gg][Rr][Aa][Mm] ;
END         : [Ee][Nn][Dd] ;
IF          : [Ii][Ff] ;
WHERE       : [Ww][Hh][Ee][Rr][Ee] ;
FOR         : [Ff][Oo][Rr] ;
ENDLOOP     : [Ee][Nn][Dd][Ll][Oo][Oo][Pp] ;
GO          : [Gg][Oo] ;
TO          : [Tt][Oo] ;
RETURN      : [Rr][Ee][Tt][Uu][Rr][Nn] ;
CONTINUE    : [Cc][Oo][Nn][Tt][Ii][Nn][Uu][Ee] ;
EXECUTE     : [Ee][Xx][Ee][Cc][Uu][Tt][Ee] ;
AUTOPRINT   : [Aa][Uu][Tt][Oo][Pp][Rr][Ii][Nn][Tt] ;
ENDAUTOPRINT: [Ee][Nn][Dd][Aa][Uu][Tt][Oo][Pp][Rr][Ii][Nn][Tt] ;
NAMES       : [Nn][Aa][Mm][Ee][Ss] ;
FREE        : [Ff][Rr][Ee][Ee] ;
PRINT       : [Pp][Rr][Ii][Nn][Tt] ;
TABULATE    : [Tt][Aa][Bb][Uu][Ll][Aa][Tt][Ee] ;

// Fortran-style dotted-word relational and logical operators.
GT          : '.' [Gg][Tt] '.' ;
LT          : '.' [Ll][Tt] '.' ;
EQ          : '.' [Ee][Qq] '.' ;
NE          : '.' [Nn][Ee] '.' ;
LE          : '.' [Ll][Ee] '.' ;
GE          : '.' [Gg][Ee] '.' ;
AND         : '.' [Aa][Nn][Dd] '.' ;
OR          : '.' [Oo][Rr] '.' ;
NOT         : '.' [Nn][Oo][Tt] '.' ;

ASSIGN      : '=' ;
LPAREN      : '(' ;
RPAREN      : ')' ;
COMMA       : ',' ;
COLON       : ':' ;
SEMI        : ';' ;
PLUS        : '+' ;
MINUS       : '-' ;
STAR        : '*' ;
SLASH       : '/' ;
POWER       : '**' ;

// Scientific-notation and plain numeric literals, e.g. 1.5E3, 2E-4, 42,
// 3.14. Must be defined before IDENT so digits aren't absorbed by it.
NUMBER
    : DIGIT+ ('.' DIGIT*)? ([Ee] [+-]? DIGIT+)?
    | '.' DIGIT+ ([Ee] [+-]? DIGIT+)?
    ;

fragment DIGIT : [0-9] ;

// Speakeasy variable/program/label names: up to 8 characters, letter
// first.
IDENT
    : [A-Za-z] [A-Za-z0-9]*
    ;

eol
    : EOL
    ;

EOL
    : [\r\n]+
    ;

WS
    : [ \t]+ -> skip
    ;

COMMENT
    : '*' ~[\r\n]* -> skip
    ;
