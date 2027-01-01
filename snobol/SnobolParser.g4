/*
[The "BSD licence"]
Copyright (c) 2012 Tom Everett
All rights reserved.
Redistribution and use in source and binary forms, with or without
modification, are permitted provided that the following conditions
are met:
1. Redistributions of source code must retain the above copyright
notice, this list of conditions and the following disclaimer.
2. Redistributions in binary form must reproduce the above copyright
notice, this list of conditions and the following disclaimer in the
documentation and/or other materials provided with the distribution.
3. The name of the author may not be used to endorse or promote products
derived from this software without specific prior written permission.
THIS SOFTWARE IS PROVIDED BY THE AUTHOR ``AS IS'' AND ANY EXPRESS OR
IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES
OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED.
IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR ANY DIRECT, INDIRECT,
INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT
NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
(INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF
THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
*/

// $antlr-format alignTrailingComments true, columnLimit 150, minEmptyLines 1, maxEmptyLinesToKeep 1, reflowComments false, useTab false
// $antlr-format allowShortRulesOnASingleLine false, allowShortBlocksOnASingleLine true, alignSemicolons hanging, alignColons hanging

parser grammar SnobolParser;

options {
    tokenVocab = SnobolLexer;
}

prog
    : lin+ EOF
    ;

lin
    : line? EOL
    ;

line
    : (label? subject pattern? (EQ expression+)? (COLON transfer)?)
    | (COLON transfer)
    | (COMMENT | END)
    ;

label
    : STRING
    ;

subject
    : (AMP? STRING (LBRACK STRING (COMMA STRING)* RBRACK)?)
    ;

pattern
    : STRINGLITERAL1
    | STRINGLITERAL2
    ;

expression
    : multiplyingExpression ((PLUS | MINUS) multiplyingExpression)*
    ;

multiplyingExpression
    : powExpression ((TIMES | DIV) powExpression)*
    ;

powExpression
    : atom (POW expression)?
    ;

atom
    : (STRINGLITERAL1 | STRINGLITERAL2 | INTEGER)
    | subject
    | command
    | LBRACK expression (COMMA expression)* RBRACK
    | LPAREN expression RPAREN
    ;

command
    : ident
    | differ
    | eq
    | ne
    | ge
    | gt
    | le
    | lt
    | integer
    | lgt
    | atan
    | chop
    | cos
    | exp
    | ln
    | remdr
    | sin
    | tan
    | date
    | dupl
    | reverse
    | replace
    | size
    | trim
    | array_
    | convert
    | sort
    | table
    | break_
    ;

ident
    : K_IDENT LPAREN expression RPAREN
    ;

differ
    : K_DIFFER LPAREN expression RPAREN
    ;

eq
    : K_EQ LPAREN expression RPAREN
    ;

ne
    : K_NE LPAREN expression RPAREN
    ;

ge
    : K_GE LPAREN expression RPAREN
    ;

gt
    : K_GT LPAREN expression RPAREN
    ;

le
    : K_LE LPAREN expression RPAREN
    ;

lt
    : K_LT LPAREN expression RPAREN
    ;

integer
    : K_INTEGER LPAREN expression RPAREN
    ;

lgt
    : K_LGT LPAREN expression RPAREN
    ;

atan
    : K_ATAN LPAREN expression RPAREN
    ;

chop
    : K_CHOP LPAREN expression RPAREN
    ;

cos
    : K_COS LPAREN expression RPAREN
    ;

exp
    : K_EXP LPAREN expression RPAREN
    ;

ln
    : K_LN LPAREN expression RPAREN
    ;

remdr
    : K_REMDR LPAREN expression RPAREN
    ;

sin
    : K_SIN LPAREN expression RPAREN
    ;

tan
    : K_TAN LPAREN expression RPAREN
    ;

dupl
    : K_DUPL LPAREN expression COMMA expression RPAREN
    ;

reverse
    : K_REVERSE LPAREN expression RPAREN
    ;

date
    : K_DATE LPAREN RPAREN
    ;

replace
    : K_REPLACE LPAREN expression COMMA expression COMMA expression RPAREN
    ;

size
    : K_SIZE LPAREN expression RPAREN
    ;

trim
    : K_TRIM LPAREN expression RPAREN
    ;

array_
    : K_ARRAY LPAREN expression COMMA expression RPAREN
    ;

convert
    : K_CONVERT LPAREN expression COMMA expression RPAREN
    ;

table
    : K_TABLE LPAREN expression RPAREN
    ;

sort
    : K_SORT LPAREN expression RPAREN
    ;

break_
    : K_BREAK LPAREN expression RPAREN
    ;

transfer
    : (transferpre? LPAREN (label | END) RPAREN)?
    ;

transferpre
    : (K_F | K_CAPF | K_S | K_CAPS)
    ;
