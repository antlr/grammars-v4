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

// Parser grammar for Fish (><>). See fishLexer.g4 for why this is split
// out of a combined grammar (string-mode lexer modes).
//
// Fish source is a two-dimensional grid of single-character instructions;
// the instruction pointer can move in any of the four cardinal directions
// and wraps around the edges of the grid. This grammar does not model the
// stack machine, the instruction pointer, or its direction of travel; it
// only recognizes the lexical/structural shape of Fish source text: a
// grid of instruction characters organized into rows separated by
// `[\r\n]+`.

parser grammar fishParser;

options {
    tokenVocab = fishLexer;
}

program
    : row? (EOL row?)* EOF
    ;

row
    : cell+
    ;

cell
    : MOVE_RIGHT
    | MOVE_LEFT
    | MOVE_UP
    | MOVE_DOWN
    | MIRROR_SLASH
    | MIRROR_BACKSLASH
    | MIRROR_UNDERSCORE
    | MIRROR_PIPE
    | MIRROR_HASH
    | RANDOM_DIR
    | TRAMPOLINE
    | COND_TRAMPOLINE
    | JUMP
    | END
    | HEXDIGIT
    | PLUS
    | MINUS
    | TIMES
    | DIVIDE
    | MODULO
    | EQUALS
    | GREATER_CMP
    | LESS_CMP
    | DUPLICATE
    | REMOVE
    | SWAP2
    | SWAP3
    | SHIFT_RIGHT
    | SHIFT_LEFT
    | REVERSE
    | STACK_LENGTH
    | STACK_NEW
    | STACK_END
    | OUTPUT_CHAR
    | OUTPUT_NUM
    | INPUT_CHAR
    | REGISTER
    | GET
    | PUT
    | TIMEWARP
    | stringLiteral
    ;

stringLiteral
    : SQUOTE SQ_CHAR* SQ_END
    | DQUOTE DQ_CHAR* DQ_END
    ;
