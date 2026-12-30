/*
 * VBScript grammar for ANTLR4.
 *
 * VBScript (1996) is Microsoft's lightweight, untyped dialect of Visual Basic,
 * used for classic ASP server-side pages, Windows Script Host (.vbs) files, and
 * Internet Explorer client-side scripting. Unlike VB6/VBA it has no static
 * typing (every variable is a Variant), no Declare/LibAlias statements for
 * calling native DLLs, no file-I/O statements built into the language syntax
 * (file access goes through the FileSystemObject COM object, which parses as
 * ordinary identifier/member-call expressions), and no forms/controls syntax.
 *
 * This grammar is deliberately simpler than vb6/VisualBasic6Parser.g4 and
 * vba/vba6/vba.g4: it does not track whitespace to disambiguate member calls
 * from contextual "With" calls, because VBScript's actual syntax does not
 * require that distinction (it is always written as "obj.Member", never
 * "obj .Member" vs ". Member" inside a With block the way VB6/VBA allow).
 *
 * Entry rule: script
 */

grammar vbscript;

options {
    caseInsensitive = true;
}

// ------------------------------------------------------------------
// parser rules
// ------------------------------------------------------------------

script
    : separator* (globalStmt (separator+ globalStmt)*)? separator* EOF
    ;

globalStmt
    : classDecl
    | subDecl
    | functionDecl
    | statement
    ;

statementList
    : statement (separator+ statement)*
    ;

statement
    : optionExplicitStmt
    | dimStmt
    | redimStmt
    | constStmt
    | ifStmt
    | forEachStmt
    | forStmt
    | doLoopStmt
    | whileWendStmt
    | selectCaseStmt
    | withStmt
    | onErrorStmt
    | exitStmt
    | eraseStmt
    | setStmt
    | callStmt
    | assignStmt
    | implicitCallStmt
    ;

separator
    : NEWLINE
    | COLON
    ;

optionExplicitStmt
    : OPTION EXPLICIT_
    ;

dimStmt
    : DIM dimVar (COMMA dimVar)*
    ;

dimVar
    : IDENTIFIER (LPAREN arrayBounds? RPAREN)?
    ;

arrayBounds
    : expr (COMMA expr)*
    ;

redimStmt
    : REDIM PRESERVE? redimVar (COMMA redimVar)*
    ;

redimVar
    : IDENTIFIER LPAREN arrayBounds RPAREN
    ;

constStmt
    : visibility? CONST constItem (COMMA constItem)*
    ;

constItem
    : IDENTIFIER EQ expr
    ;

visibility
    : PUBLIC
    | PRIVATE
    ;

classDecl
    : CLASS IDENTIFIER separator+ classMember* END CLASS
    ;

classMember
    : (dimStmt | classVarDecl | constStmt | subDecl | functionDecl | propertyDecl) separator+
    ;

classVarDecl
    : visibility dimVar (COMMA dimVar)*
    ;

subDecl
    : visibility? DEFAULT_? SUB IDENTIFIER (LPAREN paramList? RPAREN)? separator+ statementList? separator* END SUB
    ;

functionDecl
    : visibility? DEFAULT_? FUNCTION IDENTIFIER (LPAREN paramList? RPAREN)? separator+ statementList? separator* END FUNCTION
    ;

propertyDecl
    : visibility? DEFAULT_? PROPERTY (GET_ | LET_ | SET_) IDENTIFIER (LPAREN paramList? RPAREN)? separator+ statementList? separator* END PROPERTY
    ;

paramList
    : param (COMMA param)*
    ;

param
    : (BYVAL | BYREF)? IDENTIFIER
    ;

ifStmt
    : IF expr THEN statement (ELSE statement)?                      # inlineIfStmt
    | ifBlock elseIfBlock* elseBlock? END IF                        # blockIfStmt
    ;

ifBlock
    : IF expr THEN separator+ statementList? separator*
    ;

elseIfBlock
    : ELSEIF expr THEN separator+ statementList? separator*
    ;

elseBlock
    : ELSE separator+ statementList? separator*
    ;

forStmt
    : FOR IDENTIFIER EQ expr TO expr (STEP expr)? separator+ statementList? separator* NEXT
    ;

forEachStmt
    : FOR EACH IDENTIFIER IN expr separator+ statementList? separator* NEXT
    ;

doLoopStmt
    : DO ((WHILE | UNTIL) expr)? separator+ statementList? separator* LOOP ((WHILE | UNTIL) expr)?
    ;

whileWendStmt
    : WHILE expr separator+ statementList? separator* WEND
    ;

selectCaseStmt
    : SELECT CASE expr separator+ caseClause* END SELECT
    ;

caseClause
    : CASE ELSE separator+ statementList? separator*
    | CASE caseExprList separator+ statementList? separator*
    ;

caseExprList
    : expr (COMMA expr)*
    ;

withStmt
    : WITH expr separator+ statementList? separator* END WITH
    ;

onErrorStmt
    : ON ERROR_ (RESUME NEXT | GOTO INTEGER_LITERAL)
    ;

exitStmt
    : EXIT (DO | FOR | SUB | FUNCTION | PROPERTY)
    ;

eraseStmt
    : ERASE IDENTIFIER (COMMA IDENTIFIER)*
    ;

setStmt
    : SET_ lvalue EQ expr
    ;

assignStmt
    : lvalue EQ expr
    ;

callStmt
    : CALL expr
    ;

implicitCallStmt
    : DOT? IDENTIFIER postfixSuffix* (callArg (COMMA callArg)*)?
    ;

callArg
    : expr
    ;

lvalue
    : postfixExpr
    ;

// ------------------------------------------------------------------
// expressions, lowest to highest precedence
// ------------------------------------------------------------------

expr
    : exprImp
    ;

exprImp
    : exprEqv (IMP exprEqv)*
    ;

exprEqv
    : exprXor (EQV exprXor)*
    ;

exprXor
    : exprOr (XOR exprOr)*
    ;

exprOr
    : exprAnd (OR exprAnd)*
    ;

exprAnd
    : exprNot (AND exprNot)*
    ;

exprNot
    : NOT exprNot
    | exprCompare
    ;

exprCompare
    : exprConcat ((EQ | NEQ | LT | GT | LEQ | GEQ | IS | LIKE) exprConcat)*
    ;

exprConcat
    : exprAdd (AMP exprAdd)*
    ;

exprAdd
    : exprMod ((PLUS | MINUS) exprMod)*
    ;

exprMod
    : exprIntDiv (MOD exprIntDiv)*
    ;

exprIntDiv
    : exprMul (INTDIV exprMul)*
    ;

exprMul
    : exprUnary ((MUL | DIV) exprUnary)*
    ;

exprUnary
    : MINUS exprUnary
    | PLUS exprUnary
    | exprPow
    ;

exprPow
    : postfixExpr (POW exprUnary)?
    ;

postfixExpr
    : atom postfixSuffix*
    ;

postfixSuffix
    : DOT IDENTIFIER
    | LPAREN argList? RPAREN
    ;

argList
    : expr? (COMMA expr?)*
    ;

atom
    : literal
    | ME
    | NEW IDENTIFIER
    | LPAREN expr RPAREN
    | DOT IDENTIFIER
    | IDENTIFIER
    ;

literal
    : INTEGER_LITERAL
    | FLOAT_LITERAL
    | HEX_LITERAL
    | OCT_LITERAL
    | STRING_LITERAL
    | TRUE_
    | FALSE_
    | NOTHING
    | NULL_
    | EMPTY
    ;

// ------------------------------------------------------------------
// lexer rules
// ------------------------------------------------------------------

AND: 'AND';
OR: 'OR';
NOT: 'NOT';
XOR: 'XOR';
EQV: 'EQV';
IMP: 'IMP';
MOD: 'MOD';
IS: 'IS';
LIKE: 'LIKE';
DIM: 'DIM';
REDIM: 'REDIM';
PRESERVE: 'PRESERVE';
CONST: 'CONST';
PUBLIC: 'PUBLIC';
PRIVATE: 'PRIVATE';
DEFAULT_: 'DEFAULT';
CLASS: 'CLASS';
END: 'END';
SUB: 'SUB';
FUNCTION: 'FUNCTION';
PROPERTY: 'PROPERTY';
GET_: 'GET';
LET_: 'LET';
SET_: 'SET';
IF: 'IF';
THEN: 'THEN';
ELSE: 'ELSE';
ELSEIF: 'ELSEIF';
FOR: 'FOR';
EACH: 'EACH';
IN: 'IN';
TO: 'TO';
STEP: 'STEP';
NEXT: 'NEXT';
DO: 'DO';
LOOP: 'LOOP';
WHILE: 'WHILE';
UNTIL: 'UNTIL';
WEND: 'WEND';
SELECT: 'SELECT';
CASE: 'CASE';
WITH: 'WITH';
ON: 'ON';
ERROR_: 'ERROR';
RESUME: 'RESUME';
GOTO: 'GOTO';
EXIT: 'EXIT';
CALL: 'CALL';
ERASE: 'ERASE';
OPTION: 'OPTION';
EXPLICIT_: 'EXPLICIT';
BYVAL: 'BYVAL';
BYREF: 'BYREF';
NEW: 'NEW';
ME: 'ME';
TRUE_: 'TRUE';
FALSE_: 'FALSE';
NOTHING: 'NOTHING';
NULL_: 'NULL';
EMPTY: 'EMPTY';

// symbols
PLUS: '+';
MINUS: '-';
MUL: '*';
DIV: '/';
INTDIV: '\\';
POW: '^';
AMP: '&';
EQ: '=';
NEQ: '<>';
LEQ: '<=';
GEQ: '>=';
LT: '<';
GT: '>';
LPAREN: '(';
RPAREN: ')';
COMMA: ',';
DOT: '.';
COLON: ':';

// literals
STRING_LITERAL
    : '"' (~["\r\n] | '""')* '"'
    ;

HEX_LITERAL
    : '&H' [0-9A-F]+
    ;

OCT_LITERAL
    : '&O' [0-7]+
    ;

fragment DIGIT
    : [0-9]
    ;

FLOAT_LITERAL
    : DIGIT* '.' DIGIT+ (('E') ('+' | '-')? DIGIT+)?
    | DIGIT+ ('E') ('+' | '-')? DIGIT+
    ;

INTEGER_LITERAL
    : DIGIT+
    ;

// identifier (after all keywords, so keywords win on exact match)
IDENTIFIER
    : [A-Z_] [A-Z0-9_]*
    ;

// Rem-style comments: 'REM' must be followed by whitespace to avoid swallowing
// identifiers such as "Remove"; a bare apostrophe comment has no such issue.
REMCOMMENT
    : 'REM' [ \t] ~[\r\n]* -> skip
    ;

LINE_COMMENT
    : '\'' ~[\r\n]* -> skip
    ;

// line continuation: whitespace, underscore, newline is treated as whitespace,
// not a statement separator
LINE_CONTINUATION
    : [ \t]+ '_' [ \t]* '\r'? '\n' [ \t]* -> skip
    ;

NEWLINE
    : ('\r'? '\n')+
    ;

WS
    : [ \t]+ -> skip
    ;
