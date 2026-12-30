/*
BSD License

Grammar for the Oz programming language (as implemented by the Mozart
Programming System).

Copyright (c) 2024, The ANTLR Project. All rights reserved.

Redistribution and use in source and binary forms, with or without
modification, are permitted provided that the following conditions
are met:

1. Redistributions of source code must retain the above copyright
   notice, this list of conditions and the following disclaimer.
2. Redistributions in binary form must reproduce the above copyright
   notice, this list of conditions and the following disclaimer in the
   documentation and/or other materials provided with the distribution.
3. Neither the name of the copyright holder nor the names of its
   contributors may be used to endorse or promote products derived from
   this software without specific prior written permission.

THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS"
AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE
ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE
LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR
CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF
SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS
INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN
CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE)
ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
POSSIBILITY OF SUCH DAMAGE.
*/

parser grammar OzParser;

options { tokenVocab = OzLexer; }

program
    : statement* EOF
    ;

statement
    : localStmt
    | declareStmt
    | ifStmt
    | caseStmt
    | forStmt
    | threadStmt
    | procDecl
    | funDecl
    | skipStmt
    | returnStmt
    | unifyStmt
    | exprStmt
    ;

localStmt
    : LOCAL variable+ (IN statement*)? END
    ;

declareStmt
    : DECLARE variable+ (IN statement*)? END?
    ;

ifStmt
    : IF expr THEN statement*
      (ELSEIF expr THEN statement*)*
      (ELSE statement*)?
      END
    ;

caseStmt
    : CASE expr OF casePattern THEN statement*
      (BOX casePattern THEN statement*)*
      (ELSE statement*)?
      END
    ;

casePattern
    : pattern
    ;

pattern
    : primaryPattern (PIPE primaryPattern)*
    ;

primaryPattern
    : atomPattern
    | variable
    | INT
    | STRING
    | recordPattern
    | listPattern
    ;

atomPattern
    : ATOM
    ;

recordPattern
    : ATOM LPAREN patternFeature* RPAREN
    ;

patternFeature
    : (featureLabel COLON)? pattern
    ;

listPattern
    : LBRACKET pattern* RBRACKET
    ;

forStmt
    : FOR variable IN expr (DOTDOT expr)? DO statement* END
    ;

threadStmt
    : THREAD statement* END
    ;

procDecl
    : PROC LBRACE (variable | ATOM) formalParams RBRACE statement* END
    ;

funDecl
    : FUN LBRACE (variable | ATOM) formalParams RBRACE statement* END
    ;

formalParams
    : variable*
    ;

skipStmt
    : SKIP_
    ;

returnStmt
    : RETURN expr
    ;

unifyStmt
    : expr EQ expr
    ;

exprStmt
    : expr
    ;

expr
    : LPAREN expr RPAREN                           # parenExpr
    | call                                         # callExpr
    | record                                       # recordExpr
    | list                                         # listExpr
    | NOT expr                                     # notExpr
    | MINUS expr                                   # negExpr
    | expr DOT (featureLabel | variable)           # featureAccessExpr
    | expr op=(STAR | SLASH) expr                  # mulExpr
    | expr op=(PLUS | MINUS) expr                  # addExpr
    | expr PIPE expr                                # consExpr
    | expr op=(EQEQ | NEQ | LE | GE | LT | GT) expr # relExpr
    | expr ANDTHEN expr                            # andExpr
    | expr ORELSE expr                             # orExpr
    | atom                                         # atomExpr
    | variable                                     # varExpr
    | INT                                          # intExpr
    | FLOAT                                        # floatExpr
    | STRING                                       # stringExpr
    | TRUE_                                        # trueExpr
    | FALSE_                                       # falseExpr
    | UNIT                                         # unitExpr
    | DOLLAR                                       # dollarExpr
    ;

call
    : LBRACE (variable | atom) expr* RBRACE
    ;

record
    : ATOM LPAREN feature* RPAREN
    ;

feature
    : (featureLabel COLON)? expr
    ;

featureLabel
    : ATOM
    | INT
    ;

list
    : LBRACKET expr* RBRACKET
    ;

atom
    : ATOM
    ;

variable
    : VARIABLE
    | UNDERSCORE
    ;
