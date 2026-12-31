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

// A pure syntax grammar for Befunge-93. Befunge-93 source is a two-dimensional
// grid of single-character instructions, parsed row by row. This grammar does
// not model the stack machine, the instruction pointer, or the direction of
// execution; it only recognizes the lexical/structural shape of a valid
// Befunge-93 program text: a grid of instruction characters separated into
// rows by newlines.

grammar befunge;

program
    : row? (EOL row?)* EOF
    ;

row
    : cell+
    ;

cell
    : DIGIT
    | PLUS
    | MINUS
    | TIMES
    | DIVIDE
    | MODULO
    | NOT
    | GREATERTHAN
    | PUSHRIGHT
    | PUSHLEFT
    | PUSHUP
    | PUSHDOWN
    | RANDOM
    | HORIZONTAL_IF
    | VERTICAL_IF
    | STRINGMODE
    | DUPLICATE
    | SWAP
    | POP
    | OUTPUT_INT
    | OUTPUT_CHAR
    | BRIDGE
    | GET
    | PUT
    | INPUT_INT
    | INPUT_CHAR
    | END
    | SPACE
    | OTHER
    ;

EOL
    : [\r\n]+
    ;

DIGIT
    : [0-9]
    ;

PLUS
    : '+'
    ;

MINUS
    : '-'
    ;

TIMES
    : '*'
    ;

DIVIDE
    : '/'
    ;

MODULO
    : '%'
    ;

NOT
    : '!'
    ;

GREATERTHAN
    : '`'
    ;

PUSHRIGHT
    : '>'
    ;

PUSHLEFT
    : '<'
    ;

PUSHUP
    : '^'
    ;

PUSHDOWN
    : 'v'
    ;

RANDOM
    : '?'
    ;

HORIZONTAL_IF
    : '_'
    ;

VERTICAL_IF
    : '|'
    ;

STRINGMODE
    : '"'
    ;

DUPLICATE
    : ':'
    ;

SWAP
    : '\\'
    ;

POP
    : '$'
    ;

OUTPUT_INT
    : '.'
    ;

OUTPUT_CHAR
    : ','
    ;

BRIDGE
    : '#'
    ;

GET
    : 'g'
    ;

PUT
    : 'p'
    ;

INPUT_INT
    : '&'
    ;

INPUT_CHAR
    : '~'
    ;

END
    : '@'
    ;

SPACE
    : ' '
    ;

OTHER
    : .
    ;
