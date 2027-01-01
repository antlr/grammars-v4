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

/*
 * A grammar for the OpenSCAD language -- the script language used by the
 * OpenSCAD solid-modeling CAD program to describe parametric 3D (and 2D)
 * geometry as `.scad` source files.
 *
 * https://openscad.org/documentation.html
 */

parser grammar ScadParser;

options {
    tokenVocab = ScadLexer;
}

scadFile
    : statement* EOF
    ;

statement
    : SEMI
    | LBRACE statement* RBRACE
    | includeStatement
    | moduleDeclaration
    | functionDeclaration
    | assignment
    | ifStatement
    | forStatement
    | letStatement
    | moduleInstantiation
    ;

includeStatement
    : (INCLUDE | USE) PATH SEMI?
    ;

assignment
    : ID ASSIGN expr SEMI
    ;

moduleDeclaration
    : MODULE ID LPAREN parameterList? RPAREN statement
    ;

functionDeclaration
    : FUNCTION ID LPAREN parameterList? RPAREN ASSIGN expr SEMI
    ;

parameterList
    : parameter (COMMA parameter)*
    ;

parameter
    : ID (ASSIGN expr)?
    ;

ifStatement
    : IF LPAREN expr RPAREN statement (ELSE statement)?
    ;

forStatement
    : FOR LPAREN forAssignmentList RPAREN statement
    ;

letStatement
    : LET LPAREN assignmentListNoSemi RPAREN statement
    ;

forAssignmentList
    : assignmentNoSemi (COMMA assignmentNoSemi)*
    ;

assignmentNoSemi
    : ID ASSIGN expr
    ;

moduleInstantiation
    : modifier* singleModuleInstantiation
    ;

modifier
    : HASH
    | PERCENT
    | BANG
    | STAR
    ;

singleModuleInstantiation
    : ID LPAREN argumentList? RPAREN statement
    ;

argumentList
    : argument (COMMA argument)*
    ;

argument
    : ((ID | SPECIAL_VAR) ASSIGN)? expr
    ;

expr
    : expr LBRACK expr RBRACK                                 # indexExpr
    | expr DOT ID                                              # memberExpr
    | expr LPAREN argumentList? RPAREN                         # callExpr
    | <assoc=right> expr CARET expr                            # powerExpr
    | (MINUS | PLUS | BANG) expr                                # unaryExpr
    | expr (STAR | SLASH | PERCENT) expr                        # multiplicativeExpr
    | expr (PLUS | MINUS) expr                                  # additiveExpr
    | expr (LT | LE | GT | GE) expr                             # relationalExpr
    | expr (EQ | NEQ) expr                                      # equalityExpr
    | expr AND expr                                              # andExpr
    | expr OR expr                                               # orExpr
    | <assoc=right> expr QUESTION expr COLON expr               # ternaryExpr
    | LET LPAREN assignmentListNoSemi RPAREN expr               # letExpr
    | primary                                                    # primaryExpr
    ;

assignmentListNoSemi
    : assignmentNoSemi (COMMA assignmentNoSemi)*
    ;

primary
    : TRUE
    | FALSE
    | UNDEF
    | NUMBER
    | STRING
    | SPECIAL_VAR
    | ID
    | LPAREN expr RPAREN
    | rangeLiteral
    | vectorLiteral
    | listComprehension
    ;

rangeLiteral
    : LBRACK expr COLON expr (COLON expr)? RBRACK
    ;

vectorLiteral
    : LBRACK exprList? RBRACK
    ;

exprList
    : expr (COMMA expr)*
    ;

listComprehension
    : LBRACK listComprehensionElements RBRACK
    ;

listComprehensionElements
    : LET LPAREN assignmentListNoSemi RPAREN listComprehensionElements
    | FOR LPAREN forAssignmentList RPAREN listComprehensionElements
    | IF LPAREN expr RPAREN listComprehensionElements (ELSE listComprehensionElements)?
    | EACH listComprehensionElements
    | expr
    ;
