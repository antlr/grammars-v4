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

lexer grammar ScadLexer;

// keywords

MODULE
    : 'module'
    ;

FUNCTION
    : 'function'
    ;

IF
    : 'if'
    ;

ELSE
    : 'else'
    ;

FOR
    : 'for'
    ;

LET
    : 'let'
    ;

EACH
    : 'each'
    ;

INCLUDE
    : 'include' -> pushMode(PATH_MODE)
    ;

USE
    : 'use' -> pushMode(PATH_MODE)
    ;

TRUE
    : 'true'
    ;

FALSE
    : 'false'
    ;

UNDEF
    : 'undef'
    ;

// operators and punctuation

EQ
    : '=='
    ;

NEQ
    : '!='
    ;

LE
    : '<='
    ;

GE
    : '>='
    ;

ASSIGN
    : '='
    ;

LT
    : '<'
    ;

GT
    : '>'
    ;

AND
    : '&&'
    ;

OR
    : '||'
    ;

PLUS
    : '+'
    ;

MINUS
    : '-'
    ;

STAR
    : '*'
    ;

SLASH
    : '/'
    ;

PERCENT
    : '%'
    ;

CARET
    : '^'
    ;

BANG
    : '!'
    ;

QUESTION
    : '?'
    ;

COLON
    : ':'
    ;

DOT
    : '.'
    ;

COMMA
    : ','
    ;

SEMI
    : ';'
    ;

HASH
    : '#'
    ;

LPAREN
    : '('
    ;

RPAREN
    : ')'
    ;

LBRACE
    : '{'
    ;

RBRACE
    : '}'
    ;

LBRACK
    : '['
    ;

RBRACK
    : ']'
    ;

// literals and identifiers

SPECIAL_VAR
    : '$' [a-zA-Z_] [a-zA-Z0-9_]*
    ;

ID
    : [a-zA-Z_] [a-zA-Z0-9_]*
    ;

NUMBER
    : DIGIT+ ('.' DIGIT*)? EXPONENT?
    | '.' DIGIT+ EXPONENT?
    ;

STRING
    : '"' (ESC | ~["\\\r\n])* '"'
    ;

fragment ESC
    : '\\' [btnfr"\\]
    | '\\' 'u' HEXDIGIT HEXDIGIT HEXDIGIT HEXDIGIT
    ;

fragment DIGIT
    : [0-9]
    ;

fragment HEXDIGIT
    : [0-9A-Fa-f]
    ;

fragment EXPONENT
    : [eE] [+\-]? DIGIT+
    ;

// comments and whitespace

LINE_COMMENT
    : '//' ~[\r\n]* -> skip
    ;

BLOCK_COMMENT
    : '/*' .*? '*/' -> skip
    ;

WS
    : [ \t\r\n]+ -> skip
    ;

// lexer mode used right after 'include'/'use' to read the bracketed file
// path without the '<'/'>' colliding with the relational operators

mode PATH_MODE;

PATH_WS
    : [ \t\r\n]+ -> skip
    ;

PATH
    : '<' ~[<>\r\n]* '>' -> popMode
    ;
