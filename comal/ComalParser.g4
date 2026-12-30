/*
 * COMAL-80 (Common Algorithmic Language)
 *
 * Copyright (c) 2026
 * SPDX-License-Identifier: MIT
 */

parser grammar ComalParser;

options {
    tokenVocab = ComalLexer;
}

program: topLevel* EOF;

topLevel: blankLine | stmtLine | whileBlock | repeatBlock | ifBlock | forBlock | caseBlock | procBlock | funcBlock;

blankLine: NEWLINE;

block: blankLine | stmtLine | whileBlock | repeatBlock | ifBlock | forBlock | caseBlock;

stmtLine: NUMBER? simpleStatement NEWLINE+;

// WHILE
whileBlock: whileLine block* endWhileLine;
whileLine: NUMBER? WHILE expr DO? NEWLINE+;
endWhileLine: NUMBER? ENDWHILE NEWLINE+;

// REPEAT
repeatBlock: repeatLine block* untilLine;
repeatLine: NUMBER? REPEAT NEWLINE+;
untilLine: NUMBER? UNTIL expr NEWLINE+;

// FOR
forBlock: forLine block* nextLine;
forLine: NUMBER? FOR IDENT ASSIGN expr TO expr (STEP expr)? DO? NEWLINE+;
nextLine: NUMBER? NEXT IDENT? NEWLINE+;

// IF
ifBlock: ifLine block* elifPart* elsePart? endIfLine;
ifLine: NUMBER? IF expr THEN NEWLINE+;
elifPart: elifLine block*;
elifLine: NUMBER? ELIF expr THEN NEWLINE+;
elsePart: elseLine block*;
elseLine: NUMBER? ELSE NEWLINE+;
endIfLine: NUMBER? ENDIF NEWLINE+;

// CASE
caseBlock: caseLine whenPart+ otherwisePart? endCaseLine;
caseLine: NUMBER? CASE expr OF NEWLINE+;
whenPart: whenLine block*;
whenLine: NUMBER? WHEN exprList NEWLINE+;
otherwisePart: otherwiseLine block*;
otherwiseLine: NUMBER? OTHERWISE NEWLINE+;
endCaseLine: NUMBER? ENDCASE NEWLINE+;

// PROC
procBlock: procLine block* endProcLine;
procLine: NUMBER? PROC IDENT paramList? CLOSED? NEWLINE+;
endProcLine: NUMBER? ENDPROC IDENT? NEWLINE+;

// FUNC
funcBlock: funcLine block* endFuncLine;
funcLine: NUMBER? FUNC IDENT paramList? CLOSED? NEWLINE+;
endFuncLine: NUMBER? ENDFUNC IDENT? NEWLINE+;

paramList: LPAREN param (COMMA param)* RPAREN;
param: REF? IDENT;

simpleStatement:
    assignStmt
    | callStmt
    | printStmt
    | inputStmt
    | dimStmt
    | returnStmt
    | localStmt
    | shortIfStmt
    | exitStmt
    | stopStmt
;

assignTarget: IDENT (LPAREN argList RPAREN)?;
assignStmt: assignTarget ASSIGN expr;
callStmt: IDENT (LPAREN argList? RPAREN)?;
argList: expr (COMMA expr)*;
printStmt: PRINT printArgs?;
printArgs: printItem ((COMMA | SEMI) printItem?)*;
printItem: expr;
inputStmt: INPUT STRING (COMMA | SEMI)? inputTargetList;
inputTargetList: assignTarget (COMMA assignTarget)*;
identList: IDENT (COMMA IDENT)*;
dimStmt: DIM dimItem (COMMA dimItem)*;
dimItem: IDENT LPAREN expr (COMMA expr)* RPAREN;
returnStmt: RETURN expr?;
localStmt: LOCAL identList;
shortIfStmt: IF expr THEN simpleStatement (ELSE simpleStatement)?;
exitStmt: EXIT;
stopStmt: STOP;

exprList: expr (COMMA expr)*;

expr: orExpr;
orExpr: andExpr (OR andExpr)*;
andExpr: notExpr (AND notExpr)*;
notExpr: NOT notExpr | relExpr;
relExpr: addExpr (relOp addExpr)?;
relOp: EQ | NEQ | LT | GT | LE | GE;
addExpr: mulExpr ((PLUS | MINUS | AMPERSAND) mulExpr)*;
mulExpr: unaryExpr ((STAR | SLASH | DIV | MOD) unaryExpr)*;
unaryExpr: (PLUS | MINUS)? powExpr;
powExpr: primary (CARET unaryExpr)?;
primary:
    NUMBER
    | STRING
    | TRUE_
    | FALSE_
    | funcCall
    | IDENT
    | LPAREN expr RPAREN
;
funcCall: IDENT LPAREN argList? RPAREN;
