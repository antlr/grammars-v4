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

// A grammar for the core reader (s-expression) syntax of Interlisp, as
// described in the "Medley Reference Manual, Volume I: Language" (the direct
// descendant of the classic Interlisp-D Reference Manual by Warren
// Teitelman), saved locally at docs/Medley-Language-Reference-Manual.pdf.
// This grammar covers: litatoms (symbols), numbers (integers and
// floating-point), strings, dotted pairs / lists, and the quote reader
// macro. It deliberately verifies only the base reader syntax, not the
// environment/editor-level "CLISP" English-like syntax extension (see the
// README for what was and wasn't confirmed from the manual).
//
// Distinguishing, manual-verified Interlisp reader details that differ from
// generic/Common Lisp conventions and are reflected below:
//   - The string escape character is "%", not "\" (Chapter 4, "Strings"):
//     a string is a '"' followed by any characters except '"' and '%',
//     terminated by '"'; "%" followed by any character inserts that
//     character literally, including '"' or '%' itself.
//   - The single-escape character for making a symbol out of otherwise
//     special characters is also "%" (not "\", which is the Common Lisp
//     convention also mentioned for comparison in the manual's SEdit
//     chapter); "|" is the multiple-escape character, exactly as in Common
//     Lisp.
//   - A floating-point number requires a "." or an "E" exponent marker to
//     be present (Chapter 7, "Numbers and Arithmetic Functions"); a bare
//     sequence of digits is always an integer, and tokens like "1000D" or
//     "1E3D" are explicitly called out in the manual as ordinary litatoms,
//     not numbers, because "D"/"F" are not valid Interlisp exponent
//     markers (only "E" is).

// $antlr-format alignTrailingComments true, columnLimit 150, minEmptyLines 1, maxEmptyLinesToKeep 1, reflowComments false, useTab false
// $antlr-format allowShortRulesOnASingleLine false, allowShortBlocksOnASingleLine true, alignSemicolons hanging, alignColons hanging

grammar Interlisp;

file_
    : form* EOF
    ;

form
    : atom
    | list
    | quoteForm
    ;

list
    : LPAREN form* (DOT form)? RPAREN
    ;

quoteForm
    : QUOTE form
    ;

atom
    : symbolName
    | NUMBER
    | STRING
    ;

symbolName
    : SYMBOL
    | ESCAPED_SYMBOL
    ;

// -------------------- lexer --------------------

LPAREN
    : '('
    ;

RPAREN
    : ')'
    ;

DOT
    : '.'
    ;

QUOTE
    : '\''
    ;

LINE_COMMENT
    : ';' ~[\r\n]* -> skip
    ;

STRING
    : '"' (ESC_SEQ | ~["%])* '"'
    ;

fragment ESC_SEQ
    : '%' .
    ;

NUMBER
    : SIGN? DIGIT+ '.' DIGIT* EXPONENT?
    | SIGN? '.' DIGIT+ EXPONENT?
    | SIGN? DIGIT+ EXPONENT
    | SIGN? DIGIT+ '.'
    | SIGN? DIGIT+
    ;

fragment SIGN
    : [+-]
    ;

fragment DIGIT
    : [0-9]
    ;

fragment EXPONENT
    : [eE] SIGN? DIGIT+
    ;

ESCAPED_SYMBOL
    : '|' (~[|%] | '%' .)* '|'
    ;

SYMBOL
    : SYM_CHAR+
    ;

fragment SYM_CHAR
    : ~[ \t\r\n\f()'"%|;]
    | '%' .
    ;

WS
    : [ \t\r\n\f]+ -> skip
    ;
