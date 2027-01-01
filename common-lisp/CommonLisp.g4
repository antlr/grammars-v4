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

// A grammar for the reader syntax of ANSI Common Lisp (ANSI INCITS 226-1994).
// This grammar parses the s-expression reader grammar shared by every Common
// Lisp program (defun, let, cond, loop, ...), along with the CL-specific
// reader macros: vectors #(...), function references #'x, character
// literals #\x, block comments #| ... |#, bit vectors #*101, uninterned
// symbols #:foo, read-time conditionals #+/#-, read-time eval #., radix
// numbers #b/#o/#x/#nr, complex numbers #c(...), keyword symbols :foo,
// package-qualified symbols pkg:sym / pkg::sym, and pipe-escaped symbols
// |Foo Bar|. See the README for scope notes (this grammar recognizes reader
// syntax; it does not itself implement macro expansion or evaluation).

// $antlr-format alignTrailingComments true, columnLimit 150, minEmptyLines 1, maxEmptyLinesToKeep 1, reflowComments false, useTab false
// $antlr-format allowShortRulesOnASingleLine false, allowShortBlocksOnASingleLine true, alignSemicolons hanging, alignColons hanging

grammar CommonLisp;

program
    : form* EOF
    ;

form
    : atom
    | list
    | vectorLiteral
    | quoteForm
    | quasiquoteForm
    | unquoteSplicingForm
    | unquoteForm
    | functionQuoteForm
    | readerMacro
    ;

list
    : LPAREN form* (DOT form)? RPAREN
    ;

vectorLiteral
    : HASH_LPAREN form* RPAREN
    ;

quoteForm
    : QUOTE form
    ;

quasiquoteForm
    : BACKQUOTE form
    ;

unquoteSplicingForm
    : UNQUOTE_SPLICING form
    ;

unquoteForm
    : UNQUOTE form
    ;

functionQuoteForm
    : SHARP_QUOTE form
    ;

readerMacro
    : bitVector
    | uninternedSymbol
    | readEval
    | featurePlus
    | featureMinus
    | complexNumber
    ;

bitVector
    : BIT_VECTOR
    ;

uninternedSymbol
    : SHARP_COLON symbolName
    ;

readEval
    : SHARP_DOT form
    ;

featurePlus
    : SHARP_PLUS form form
    ;

featureMinus
    : SHARP_MINUS form form
    ;

complexNumber
    : SHARP_C list
    ;

atom
    : symbolName
    | KEYWORD
    | STRING
    | NUMBER
    | RADIX_NUMBER
    | CHAR_LITERAL
    ;

symbolName
    : SYMBOL
    | ESCAPED_SYMBOL
    ;

// -------------------- lexer --------------------

HASH_LPAREN
    : '#('
    ;

SHARP_QUOTE
    : '#\''
    ;

SHARP_COLON
    : '#:'
    ;

SHARP_DOT
    : '#.'
    ;

SHARP_PLUS
    : '#+'
    ;

SHARP_MINUS
    : '#-'
    ;

SHARP_C
    : '#c'
    | '#C'
    ;

BIT_VECTOR
    : '#*' [01]*
    ;

RADIX_NUMBER
    : '#' [bBoOxX] SIGN? [0-9a-fA-F]+
    | '#' DIGIT+ [rR] SIGN? [0-9a-zA-Z]+
    ;

BLOCK_COMMENT
    : '#|' .*? '|#' -> skip
    ;

LINE_COMMENT
    : ';' ~[\r\n]* -> skip
    ;

CHAR_LITERAL
    : '#\\' . SYM_CHAR*
    ;

STRING
    : '"' (ESC_SEQ | ~["\\])* '"'
    ;

fragment ESC_SEQ
    : '\\' .
    ;

NUMBER
    : SIGN? DIGIT+ '/' DIGIT+
    | SIGN? DIGIT+ '.' DIGIT* EXPONENT?
    | SIGN? '.' DIGIT+ EXPONENT?
    | SIGN? DIGIT+ EXPONENT?
    | SIGN? DIGIT+ '.'
    ;

fragment SIGN
    : [+-]
    ;

fragment DIGIT
    : [0-9]
    ;

fragment EXPONENT
    : [eEsSfFdDlL] SIGN? DIGIT+
    ;

DOT
    : '.'
    ;

LPAREN
    : '('
    ;

RPAREN
    : ')'
    ;

QUOTE
    : '\''
    ;

BACKQUOTE
    : '`'
    ;

UNQUOTE_SPLICING
    : ',@'
    ;

UNQUOTE
    : ','
    ;

KEYWORD
    : ':' SYM_CHAR*
    ;

ESCAPED_SYMBOL
    : '|' (~[|\\] | '\\' .)* '|'
    ;

SYMBOL
    : SYM_START SYM_CHAR*
    ;

fragment SYM_START
    : ~[ \t\r\n\f()'"`,;|#\\:]
    ;

fragment SYM_CHAR
    : ~[ \t\r\n\f()'"`,;|\\]
    ;

WS
    : [ \t\r\n\f]+ -> skip
    ;
