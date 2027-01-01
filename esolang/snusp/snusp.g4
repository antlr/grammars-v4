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

// A structural (non-interpreting) grammar for SNUSP, a two-dimensional
// esoteric language described at https://esolangs.org/wiki/SNUSP.
//
// SNUSP source is a grid: a sequence of lines, each line a sequence of
// instruction characters, whitespace, and arbitrary "no-op" characters used
// as labels/comments. This grammar only recognizes that grid structure; it
// does not model instruction-pointer movement, mirrors, call stacks, or any
// other runtime semantics.
//
// Scope: this grammar covers Core SNUSP (`> < + - , . \ / ! ?` and the `$`
// start marker) and Modular SNUSP (`@` and `#`). Bloated SNUSP's
// thread/2D-data extensions (`:` `;` `&` `%`) are out of scope; see the
// grammar's README for details. Any character that is not one of the
// recognized instruction characters is a NOOP (comment/filler), matching
// the "any character not attached to a command ... does nothing" rule on
// the esolangs.org page.

grammar snusp;

program
    : line* EOF
    ;

line
    : cell+ EOL?
    | EOL
    ;

cell
    : RIGHT
    | LEFT
    | INCR
    | DECR
    | READ
    | WRITE
    | LURD
    | RULD
    | BANG
    | SKIPZ
    | START
    | ENTER
    | LEAVE
    | NOOP
    ;

RIGHT
    : '>'
    ;

LEFT
    : '<'
    ;

INCR
    : '+'
    ;

DECR
    : '-'
    ;

READ
    : ','
    ;

WRITE
    : '.'
    ;

LURD
    : '\\'
    ;

RULD
    : '/'
    ;

BANG
    : '!'
    ;

SKIPZ
    : '?'
    ;

START
    : '$'
    ;

ENTER
    : '@'
    ;

LEAVE
    : '#'
    ;

EOL
    : [\r\n]+
    ;

WS
    : [ \t]+ -> skip
    ;

NOOP
    : .
    ;
