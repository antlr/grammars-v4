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

// A token-level grammar for GolfScript (https://esolangs.org/wiki/GolfScript,
// https://www.golfscript.com/golfscript/syntax.html). GolfScript is a
// stack-based, concatenative golfing language: a program is simply a
// sequence of terms (integers, strings, blocks, arrays, identifiers, and
// single/multi-character builtin operators) that are executed left to
// right against an implicit stack. This grammar models the lexical and
// syntactic structure only; it does not implement any stack semantics.

grammar golfscript;

program
    : term* EOF
    ;

term
    : INT
    | SQ_STRING
    | DQ_STRING
    | block
    | array
    | IDENTIFIER
    | OP
    ;

block
    : LBRACE term* RBRACE
    ;

array
    : LBRACKET term* RBRACKET
    ;

LBRACE
    : '{'
    ;

RBRACE
    : '}'
    ;

LBRACKET
    : '['
    ;

RBRACKET
    : ']'
    ;

// Identifiers / variable names / builtin words (e.g. "if", "puts", "zip").
IDENTIFIER
    : [a-zA-Z_] [a-zA-Z0-9_]*
    ;

// Integer literal; the official tokenizer accepts an optional leading '-'
// as part of the number token itself (so "5-3" lexes as 5, then -3).
INT
    : '-'? [0-9]+
    ;

// Single-quoted string: only \\ and \' are recognized escapes; every other
// backslash is literal.
SQ_STRING
    : '\'' ('\\' ['\\] | ~['\\])* '\''
    ;

// Double-quoted string: backslash escapes any following character.
DQ_STRING
    : '"' ('\\' . | ~["\\])* '"'
    ;

// Line comment.
COMMENT
    : '#' ~[\r\n]* -> skip
    ;

// Every remaining builtin-operator punctuation character is its own token.
OP
    : [;.\\@!`~,&|^$()+*/%<>=?:-]
    ;

EOL
    : [\r\n]+ -> skip
    ;

WS
    : [ \t]+ -> skip
    ;
