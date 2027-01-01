/*
 * Gambas grammar for ANTLR4.
 *
 * Gambas (https://gambas.sourceforge.net/, https://gambaswiki.org/wiki) is a
 * free/open-source Visual-Basic-compatible RAD (Rapid Application Development)
 * language and IDE for Linux. A Gambas project is made of ".class" source
 * files (plus form/module files sharing the same basic statement grammar);
 * this grammar models the contents of one such source file: a sequence of
 * top-level field/constant declarations, SUB/FUNCTION/PROPERTY method
 * declarations, and (for a module-style file) ordinary statements.
 *
 * Gambas differs from the sibling vb6/vba/vbscript grammars in this
 * repository in several concrete, syntactic ways (see gambas/README.md for
 * the full comparison):
 *   - identifiers are case-sensitive (vb6/vba/vbscript identifiers are not);
 *   - block statements are closed with "END IF"/"ENDIF" (both spellings are
 *     accepted), "WEND", "NEXT", "LOOP", "END SELECT", or plain "END" for
 *     methods -- never a repeated "END SUB"/"END FUNCTION";
 *   - PUBLIC/PRIVATE/STATIC visibility keywords are mandatory on every
 *     top-level SUB/FUNCTION/PROPERTY declaration and on every class field;
 *   - object creation uses "NEW ClassName(...) [AS "EventName"]", and a
 *     DIM/field declaration can combine a type with inline array bounds
 *     ("DIM a AS New Integer[9]") the way vb6/vba cannot;
 *   - the first line of a real ".class" file is conventionally the comment
 *     "' Gambas class file", which this grammar treats as an ordinary line
 *     comment rather than a directive.
 *
 * Entry rule: sourceFile
 */

grammar gambas;

options {
    caseInsensitive = true;
}

// ------------------------------------------------------------------
// parser rules
// ------------------------------------------------------------------

sourceFile
    : separator* (topLevelItem (separator+ topLevelItem)*)? separator* EOF
    ;

topLevelItem
    : inheritsStmt
    | classStmt
    | fieldDecl
    | constDecl
    | eventDecl
    | subDecl
    | functionDecl
    | propertyDecl
    | statement
    ;

statementList
    : statement (separator+ statement)*
    ;

statement
    : dimStmt
    | staticStmt
    | constDecl
    | ifStmt
    | forEachStmt
    | forStmt
    | doLoopStmt
    | whileWendStmt
    | selectCaseStmt
    | tryStmt
    | raiseStmt
    | returnStmt
    | exitStmt
    | breakStmt
    | continueStmt
    | printStmt
    | callStmt
    | assignStmt
    | implicitCallStmt
    ;

separator
    : NEWLINE
    | COLON
    ;

inheritsStmt
    : INHERITS qualifiedName
    ;

classStmt
    : CLASS IDENTIFIER
    ;

visibility
    : PUBLIC
    | PRIVATE
    ;

fieldDecl
    : visibility STATIC? IDENTIFIER (LBRACK RBRACK)? (AS typeSpec)? (EQ expr)?
      (COMMA IDENTIFIER (LBRACK RBRACK)? (AS typeSpec)? (EQ expr)?)*
    ;

constDecl
    : visibility? CONST IDENTIFIER (AS typeSpec)? EQ expr
      (COMMA IDENTIFIER (AS typeSpec)? EQ expr)*
    ;

eventDecl
    : visibility? EVENT IDENTIFIER (LPAREN paramList? RPAREN)?
    ;

dimStmt
    : DIM dimVar (COMMA dimVar)*
    ;

staticStmt
    : STATIC dimVar (COMMA dimVar)*
    ;

dimVar
    : IDENTIFIER (LBRACK RBRACK)? (AS typeSpec)? (EQ expr)?
    ;

typeSpec
    : NEW? qualifiedName (LBRACK arrayBounds? RBRACK)?
    ;

arrayBounds
    : expr (COMMA expr)*
    ;

qualifiedName
    : IDENTIFIER (DOT IDENTIFIER)*
    ;

subDecl
    : FAST? UNSAFE? STATIC? visibility (SUB | PROCEDURE) IDENTIFIER
      LPAREN paramList? RPAREN separator+
      statementList? separator*
      END
    ;

functionDecl
    : FAST? UNSAFE? STATIC? visibility FUNCTION IDENTIFIER
      LPAREN paramList? RPAREN AS typeSpec separator+
      statementList? separator*
      END
    ;

propertyDecl
    : visibility? PROPERTY (READ_ | WRITE_)? IDENTIFIER AS typeSpec
    ;

paramList
    : param (COMMA param)*
    | param (COMMA param)* COMMA ELLIPSIS
    ;

param
    : OPTIONAL? BYREF? IDENTIFIER (AS typeSpec)? (EQ expr)?
    ;

ifStmt
    : IF expr THEN statement (ELSE statement)?                       # inlineIfStmt
    | ifBlock elseIfBlock* elseBlock? endIf                          # blockIfStmt
    ;

endIf
    : END IF
    | ENDIF_
    ;

ifBlock
    : IF expr THEN? separator+ statementList? separator*
    ;

elseIfBlock
    : (ELSEIF_ | ELSE IF) expr THEN? separator+ statementList? separator*
    ;

elseBlock
    : ELSE separator+ statementList? separator*
    ;

forStmt
    : FOR IDENTIFIER (AS typeSpec)? EQ expr (TO | DOWNTO) expr (STEP expr)?
      separator+ statementList? separator* NEXT
    ;

forEachStmt
    : FOR EACH IDENTIFIER (AS typeSpec)? IN expr
      separator+ statementList? separator* NEXT
    ;

doLoopStmt
    : DO (WHILE | UNTIL)? expr? separator+ statementList? separator*
      LOOP ((WHILE | UNTIL) expr)?
    ;

whileWendStmt
    : WHILE expr separator+ statementList? separator* WEND
    ;

selectCaseStmt
    : SELECT CASE expr separator+ caseClause* END SELECT
    ;

caseClause
    : CASE (ELSE | DEFAULT) separator+ statementList? separator*
    | CASE caseExprList separator+ statementList? separator*
    ;

caseExprList
    : caseExpr (COMMA caseExpr)*
    ;

caseExpr
    : LIKE expr
    | expr (TO expr)?
    ;

tryStmt
    : TRY statement
    ;

raiseStmt
    : RAISE expr
    ;

returnStmt
    : RETURN expr?
    ;

exitStmt
    : EXIT
    ;

breakStmt
    : BREAK
    ;

continueStmt
    : CONTINUE
    ;

printStmt
    : PRINT expr (COMMA expr)*
    ;

callStmt
    : (ME DOT)? IDENTIFIER postfixSuffix* LPAREN argList? RPAREN
    ;

assignStmt
    : lvalue assignOp expr
    ;

assignOp
    : EQ
    | PLUSEQ
    | MINUSEQ
    | MULEQ
    | DIVEQ
    ;

implicitCallStmt
    : lvalue
    ;

lvalue
    : postfixExpr
    ;

// ------------------------------------------------------------------
// expressions, lowest to highest precedence
// ------------------------------------------------------------------

expr
    : exprOr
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
    : newInstanceExpr (POW exprUnary)?
    ;

newInstanceExpr
    : NEW qualifiedName (LPAREN argList? RPAREN)? (AS STRING_LITERAL)?
    | postfixExpr
    ;

postfixExpr
    : atom postfixSuffix*
    ;

postfixSuffix
    : DOT IDENTIFIER
    | LBRACK argList? RBRACK
    | LPAREN argList? RPAREN
    ;

argList
    : expr (COMMA expr)*
    ;

atom
    : literal
    | ME
    | SUPER
    | LPAREN expr RPAREN
    | LBRACK argList? RBRACK
    | IDENTIFIER
    ;

literal
    : INTEGER_LITERAL
    | FLOAT_LITERAL
    | HEX_LITERAL
    | OCT_LITERAL
    | BIN_LITERAL
    | STRING_LITERAL
    | TRUE_
    | FALSE_
    | NULL_
    ;

// ------------------------------------------------------------------
// lexer rules
// ------------------------------------------------------------------

AND: 'AND';
OR: 'OR';
NOT: 'NOT';
MOD: 'MOD';
IS: 'IS';
LIKE: 'LIKE';
DIM: 'DIM';
STATIC: 'STATIC';
CONST: 'CONST';
PUBLIC: 'PUBLIC';
PRIVATE: 'PRIVATE';
CLASS: 'CLASS';
INHERITS: 'INHERITS';
EVENT: 'EVENT';
END: 'END';
ENDIF_: 'ENDIF';
SUB: 'SUB';
PROCEDURE: 'PROCEDURE';
FUNCTION: 'FUNCTION';
PROPERTY: 'PROPERTY';
READ_: 'READ';
WRITE_: 'WRITE';
FAST: 'FAST';
UNSAFE: 'UNSAFE';
OPTIONAL: 'OPTIONAL';
BYREF: 'BYREF';
IF: 'IF';
THEN: 'THEN';
ELSE: 'ELSE';
ELSEIF_: 'ELSEIF';
FOR: 'FOR';
EACH: 'EACH';
IN: 'IN';
TO: 'TO';
DOWNTO: 'DOWNTO';
STEP: 'STEP';
NEXT: 'NEXT';
DO: 'DO';
LOOP: 'LOOP';
WHILE: 'WHILE';
UNTIL: 'UNTIL';
WEND: 'WEND';
SELECT: 'SELECT';
CASE: 'CASE';
DEFAULT: 'DEFAULT';
TRY: 'TRY';
RAISE: 'RAISE';
RETURN: 'RETURN';
EXIT: 'EXIT';
BREAK: 'BREAK';
CONTINUE: 'CONTINUE';
PRINT: 'PRINT';
NEW: 'NEW';
ME: 'ME';
SUPER: 'SUPER';
AS: 'AS';
TRUE_: 'TRUE';
FALSE_: 'FALSE';
NULL_: 'NULL';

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
PLUSEQ: '+=';
MINUSEQ: '-=';
MULEQ: '*=';
DIVEQ: '/=';
LPAREN: '(';
RPAREN: ')';
LBRACK: '[';
RBRACK: ']';
COMMA: ',';
DOT: '.';
COLON: ':';
ELLIPSIS: '...';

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

BIN_LITERAL
    : '&B' [01]+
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

// identifier (after all keywords, so keywords win on exact match); Gambas
// identifiers are case-sensitive at the symbol-table level even though the
// keywords above are matched case-insensitively (per the caseInsensitive
// option), so two tokens differing only in case still produce distinct
// IDENTIFIER token text here.
IDENTIFIER
    : [A-Z_] [A-Z0-9_]*
    ;

LINE_COMMENT
    : '\'' ~[\r\n]* -> skip
    ;

// line continuation: whitespace, underscore, newline is treated as
// whitespace, not a statement separator
LINE_CONTINUATION
    : [ \t]+ '_' [ \t]* '\r'? '\n' [ \t]* -> skip
    ;

NEWLINE
    : ('\r'? '\n')+
    ;

WS
    : [ \t]+ -> skip
    ;
