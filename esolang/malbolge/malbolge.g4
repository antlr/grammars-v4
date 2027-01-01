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

// A grammar for Malbolge (https://esolangs.org/wiki/Malbolge).
//
// Malbolge source is a flat stream of printable-ASCII "instruction"
// characters (codes 33-126, i.e. '!' through '~'). Which of the 8 real
// Malbolge opcodes a given character denotes depends on
// (ascii_code_of_char + position_index) mod 94 -- a property of *where*
// the character sits in the program, not of the character alone. That
// mapping is a semantic/execution-time concern for an interpreter, not
// something a context-free grammar can or should encode: ANTLR has no
// notion of "the index of this token in the token stream" available to
// the lexer, and baking position-dependent trit arithmetic into grammar
// actions would be both unnecessary and dishonest about what parsing a
// Malbolge program actually means syntactically. See the Notes section of
// this grammar's README for more detail.
//
// Syntactically, then, a Malbolge program is just a sequence of
// printable-ASCII instruction-character tokens, terminated by EOF.
// Whitespace (spaces, tabs, and line breaks) between instruction
// characters is permitted and ignored, matching every real Malbolge
// implementation, which loads only the non-whitespace, in-range bytes of
// the source into memory and skips everything else.

grammar malbolge;

program
    : instruction* EOF
    ;

instruction
    : INSTR
    ;

INSTR
    : [!-~]
    ;

WS
    : [ \t]+ -> skip
    ;

EOL
    : [\r\n]+ -> skip
    ;
