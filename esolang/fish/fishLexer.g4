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

// Lexer grammar for Fish (><>), the two-dimensional, stack-based esoteric
// language described at https://esolangs.org/wiki/Fish. This is a lexer
// grammar (rather than part of a combined grammar) because Fish's string
// mode -- toggled by `'` or `"`, during which every character up to the
// matching quote is pushed as a character-code literal instead of being
// interpreted as an instruction -- needs real ANTLR lexical modes, and
// ANTLR4 only allows `mode` declarations in a standalone lexer grammar.

lexer grammar fishLexer;

// Movement

MOVE_RIGHT
    : '>'
    ;

MOVE_LEFT
    : '<'
    ;

MOVE_UP
    : '^'
    ;

MOVE_DOWN
    : 'v'
    ;

// Mirrors and random direction

MIRROR_SLASH
    : '/'
    ;

MIRROR_BACKSLASH
    : '\\'
    ;

MIRROR_UNDERSCORE
    : '_'
    ;

MIRROR_PIPE
    : '|'
    ;

MIRROR_HASH
    : '#'
    ;

RANDOM_DIR
    : 'x'
    ;

// Flow control

TRAMPOLINE
    : '!'
    ;

COND_TRAMPOLINE
    : '?'
    ;

JUMP
    : '.'
    ;

END
    : ';'
    ;

TIMEWARP
    : 't'
    ;

// Literals

HEXDIGIT
    : [0-9a-f]
    ;

// Arithmetic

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
    : ','
    ;

MODULO
    : '%'
    ;

// Comparison

EQUALS
    : '='
    ;

GREATER_CMP
    : ')'
    ;

LESS_CMP
    : '('
    ;

// Stack manipulation

DUPLICATE
    : ':'
    ;

REMOVE
    : '~'
    ;

SWAP2
    : '$'
    ;

SWAP3
    : '@'
    ;

SHIFT_RIGHT
    : '}'
    ;

SHIFT_LEFT
    : '{'
    ;

REVERSE
    : 'r'
    ;

STACK_LENGTH
    : 'l'
    ;

STACK_NEW
    : '['
    ;

STACK_END
    : ']'
    ;

// Input/output

OUTPUT_CHAR
    : 'o'
    ;

OUTPUT_NUM
    : 'n'
    ;

INPUT_CHAR
    : 'i'
    ;

// Register

REGISTER
    : '&'
    ;

// Grid get/put

GET
    : 'g'
    ;

PUT
    : 'p'
    ;

// String mode

SQUOTE
    : '\'' -> pushMode(SQ_STRING)
    ;

DQUOTE
    : '"' -> pushMode(DQ_STRING)
    ;

// Rows / layout

EOL
    : [\r\n]+
    ;

SPACE
    : ' ' -> skip
    ;

OTHER
    : . -> skip
    ;

mode SQ_STRING;

SQ_END
    : '\'' -> popMode
    ;

SQ_CHAR
    : .
    ;

mode DQ_STRING;

DQ_END
    : '"' -> popMode
    ;

DQ_CHAR
    : .
    ;
