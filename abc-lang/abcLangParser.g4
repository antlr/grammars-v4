/*
BSD License
Copyright (c) 2026, Tom Everett
All rights reserved.
Redistribution and use in source and binary forms, with or without
modification, are permitted provided that the following conditions
are met:
1. Redistributions of source code must retain the above copyright
   notice, this list of conditions and the following disclaimer.
2. Redistributions in binary form must reproduce the above copyright
   notice, this list of conditions and the following disclaimer in the
   documentation and/or other materials provided with the distribution.
3. Neither the name of Tom Everett nor the names of its contributors
   may be used to endorse or promote products derived from this software
   without specific prior written permission.
THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
"AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR
A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT
HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT
LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
(INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
*/

parser grammar abcLangParser;

options {
    tokenVocab = abcLangLexer;
}

// An ABC program/module is a sequence of HOW TO definitions. Blank lines
// between definitions do not themselves produce NEWLINE tokens (the lexer
// base class folds them into the NEWLINE/DEDENT that precedes the next
// real line), so any number of NEWLINEs (including zero) may appear here.
program: NEWLINE* (howToDef NEWLINE*)* EOF;

howToDef: HOWTO (RETURN | REPORT)? template COLON suite;

template: templateWord+;

templateWord: NAME;

suite: simpleStmt NEWLINE
     | NEWLINE INDENT stmt+ DEDENT
     ;

stmt: simpleStmt NEWLINE
    | compoundStmt
    ;

simpleStmt:
      putStmt
    | writeStmt
    | readStmt
    | insertStmt
    | removeStmt
    | deleteStmt
    | setRandomStmt
    | checkStmt
    | passStmt
    | quitStmt
    | returnStmt
    | reportStmt
    | succeedStmt
    | failStmt
    | userCommand
    ;

compoundStmt:
      ifStmt
    | selectStmt
    | whileStmt
    | forStmt
    ;

ifStmt: IF expr COLON suite;

selectStmt: SELECT COLON NEWLINE INDENT selectAlt+ DEDENT;

selectAlt: (expr | ELSE) COLON suite;

whileStmt: WHILE expr COLON suite;

forStmt: FOR naming IN expr COLON suite;

naming: NAME (COMMA NAME)*;

putStmt: PUT exprList IN addressList;

writeStmt: WRITE (expr (COMMA expr)*)? SLASH?;

readStmt: READ address ((EG expr) | RAW);

insertStmt: INSERT expr IN address;

removeStmt: REMOVE expr FROM address;

deleteStmt: DELETE addressList;

setRandomStmt: SET RANDOM expr;

checkStmt: CHECK expr;

passStmt: PASS;

quitStmt: QUIT;

returnStmt: RETURN exprList;

reportStmt: REPORT expr;

succeedStmt: SUCCEED;

failStmt: FAIL;

// Calls of a user-defined HOW TO: a free mixture of literal template
// words and argument expressions, e.g. `PUSH value ON stack`.
userCommand: NAME commandArg*;

commandArg: expr;

exprList: expr (COMMA expr)*;

addressList: address (COMMA address)*;

address: NAME (LBRACK exprList RBRACK)*;

expr:
      op = (MINUS | TILDE | HASH) expr                # unaryExpr
    | KEYS expr                                        # keysExpr
    | expr LBRACK exprList RBRACK                       # indexExpr
    | expr AT expr (PIPE expr)?                          # atAddrExpr
    | expr PIPE expr                                      # pipeAddrExpr
    | expr POWER expr                                   # powExpr
    | expr op = (STAR | SLASH | MOD) expr                # mulExpr
    | expr op = (PLUS | MINUS) expr                      # addExpr
    | expr REPEAT_OP expr                                # repeatExpr
    | expr JOIN_OP expr                                  # joinExpr
    | expr op = (LT | LE | GT | GE | EQ | NE) expr        # compExpr
    | expr MEMBER expr                                   # memberExpr
    | expr NOT_MEMBER expr                               # notMemberExpr
    | NOT expr                                            # notExpr
    | expr AND expr                                       # andExpr
    | expr OR expr                                        # orExpr
    | (SOME | EACH) NAME IN expr HAS expr                 # quantifierExpr
    | NO NAME IN expr HAS expr                            # noneExpr
    | primary                                             # primaryExpr
    ;

primary:
      NUMBER                      # numberLit
    | TEXT                        # textLit
    | NAME callArg*               # nameOrCall
    | listDisplay                 # listLit
    | tableDisplay                # tableLit
    | LPAREN exprList RPAREN      # parenExpr
    ;

// A bare name is a variable reference; a name followed by more words
// and/or expressions is a call of a user-defined function/predicate
// how-to, e.g. `sign OF n` or `a subset b` (the free keyword-template
// call syntax described in the handbook).
callArg: expr;

listDisplay: LBRACE (rangeItem (SEMI rangeItem)*)? RBRACE;

rangeItem: expr (RANGE expr)?;

tableDisplay: LBRACE tableEntry (SEMI tableEntry)* RBRACE;

tableEntry: LBRACK expr RBRACK COLON expr;
