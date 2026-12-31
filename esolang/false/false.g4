/*
 [The "BSD licence"]
 Copyright (c) 2026 Tom Everett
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

// A grammar for FALSE, the minimal stack-based esoteric language designed by
// Wouter van Oortmerssen. See https://esolangs.org/wiki/FALSE and the
// original specification at https://strlen.com/files/lang/false/false.txt

grammar false;

program
    : instruction* EOF
    ;

instruction
    : INTEGER
    | CHAR_LITERAL
    | VARIABLE
    | lambda
    | STRING
    | PLUS
    | MINUS
    | STAR
    | SLASH
    | NEGATE
    | EQUALS
    | GREATER
    | AND
    | OR
    | NOT
    | DUP
    | DROP
    | SWAP
    | ROT
    | PICK
    | IF
    | WHILE
    | ASSIGN
    | FETCH
    | APPLY
    | PRINT_INT
    | PRINT_CHAR
    | READ_CHAR
    | FLUSH
    | ASM
    ;

lambda
    : LBRACKET instruction* RBRACKET
    ;

// arithmetic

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

NEGATE
    : '_'
    ;

// comparison

EQUALS
    : '='
    ;

GREATER
    : '>'
    ;

// logical / bitwise

AND
    : '&'
    ;

OR
    : '|'
    ;

NOT
    : '~'
    ;

// stack manipulation

DUP
    : '$'
    ;

DROP
    : '%'
    ;

SWAP
    : '\\'
    ;

ROT
    : '@'
    ;

PICK
    : 'ø'
    ;

// control flow

IF
    : '?'
    ;

WHILE
    : '#'
    ;

// variables

ASSIGN
    : ':'
    ;

FETCH
    : ';'
    ;

VARIABLE
    : [a-z]
    ;

// lambda application

APPLY
    : '!'
    ;

// I/O

PRINT_INT
    : '.'
    ;

PRINT_CHAR
    : ','
    ;

READ_CHAR
    : '^'
    ;

FLUSH
    : 'ß'
    ;

// lambda delimiters

LBRACKET
    : '['
    ;

RBRACKET
    : ']'
    ;

// literals

INTEGER
    : [0-9]+
    ;

CHAR_LITERAL
    : '\'' .
    ;

STRING
    : '"' ~ ["]* '"'
    ;

// inline-assembly word emitter, e.g. "123`" (original Amiga implementation)

ASM
    : '`'
    ;

// comments

COMMENT
    : '{' .*? '}' -> skip
    ;

EOL
    : [\r\n]+ -> skip
    ;

WS
    : [ \t]+ -> skip
    ;
