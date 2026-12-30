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

// A grammar for the J programming language (Ken Iverson's ASCII-based
// successor to APL, first released in 1990).
//
// J's real grammar is notoriously context-sensitive: whether a bare name
// denotes a noun (array/value), verb (function), adverb, or conjunction is
// resolved by the interpreter from how it was last assigned, not from its
// spelling, and the same token sequence can form a "hook" or a "fork"
// (trains of two or three verbs) depending on that part-of-speech
// resolution. None of that is recoverable from source text alone without a
// symbol table, so -- consistent with how this repository's apl grammar
// handles the same issue for APL -- this grammar does not attempt to
// enforce J's part-of-speech/valence rules structurally. Instead:
//
//  - Primitive verbs/adverbs/conjunctions, which in J are built from runs
//    of ASCII punctuation (optionally suffixed with "." or ":", e.g. "+",
//    "i.", "#:", "+/", "-@+/", "&:"), are lexed generically as a single
//    VERBOP token per maximal run of "symbol" characters, rather than
//    exhaustively enumerating J's hundreds of named primitives/operators
//    and their individual valences.
//  - An expression is simply a non-empty sequence of terms (numbers,
//    strings, names, operator tokens, or parenthesized subexpressions).
//    This accepts ordinary monadic/dyadic verb application, nouns formed
//    by juxtaposition ("strands", e.g. "1 2 3"), and verb trains/forks
//    (e.g. "(+/ % #)") uniformly, without trying to tell them apart.
//
// References:
//  - https://www.jsoftware.com/help/dictionary/contents.html (J Vocabulary)
//  - https://code.jsoftware.com/wiki/NuVoc
//  - https://www.jsoftware.com/help/jforc/contents.htm (J for C Programmers)

grammar j;

program
   : (sentence? NEWLINE)* sentence? EOF
   ;
   // -------------------------------------------------------------------
   // A sentence is either an assignment (local "=." or global "=:") or a
   // bare expression evaluated for its own sake.
   // -------------------------------------------------------------------

sentence
   : assignment
   | expression
   ;

assignment
   : NAME (ASSIGNLOCAL | ASSIGNGLOBAL) rhs
   ;

rhs
   : explicitDefinition
   | expression
   ;
   // -------------------------------------------------------------------
   // Explicit definition: "verb define" / "adverb define" / "monad
   // define" / "dyad define" / "conjunction define", or the older
   // numeric-code form "3 : 0" / "4 : 0" / etc., each followed by a body
   // of ordinary sentences and closed by a ")" alone on its own line.
   // -------------------------------------------------------------------

explicitDefinition
   : defHeader NEWLINE (sentence? NEWLINE)* RPAREN
   ;

defHeader
   : (KW_VERB | KW_ADVERB | KW_CONJUNCTION | KW_MONAD | KW_DYAD) KW_DEFINE
   | NUMBER VERBOP NUMBER
   ;
   // -------------------------------------------------------------------
   // Expressions: a flat sequence of terms. See the top-of-file note on
   // why this grammar does not model J's hook/fork/valence structure.
   // -------------------------------------------------------------------

expression
   : expressionTerm+
   ;

expressionTerm
   : NUMBER
   | STRING
   | NAME
   | VERBOP
   | LPAREN expression RPAREN
   ;
   // -------------------------------------------------------------------
   // Lexer
   // -------------------------------------------------------------------

NB_COMMENT
   : 'NB.' ~ [\r\n]* -> skip
   ;

WS
   : [ \t]+ -> skip
   ;

NEWLINE
   : '\r'? '\n'
   ;

ASSIGNLOCAL
   : '=.'
   ;

ASSIGNGLOBAL
   : '=:'
   ;

LPAREN
   : '('
   ;

RPAREN
   : ')'
   ;
   // Keywords used only in an explicit-definition header, e.g.
   // "verb define" or "dyad define". These take priority over NAME on a
   // tie, so a program that uses one of these five words or "define" as
   // an ordinary variable/verb name outside of a definition header is
   // outside this grammar's scope.

KW_VERB
   : 'verb'
   ;

KW_ADVERB
   : 'adverb'
   ;

KW_CONJUNCTION
   : 'conjunction'
   ;

KW_MONAD
   : 'monad'
   ;

KW_DYAD
   : 'dyad'
   ;

KW_DEFINE
   : 'define'
   ;

STRING
   : '\'' ('\'\'' | ~ ['\r\n])* '\''
   ;

fragment DIGITS
   : [0-9]+
   ;
   // A leading underscore is J's negative-number sign (e.g. "_5"); a bare
   // "_" or "__" is the (positive/negative) infinity constant.

fragment SIGNED_DIGITS
   : '_'? DIGITS
   ;

fragment FLOATPART
   : SIGNED_DIGITS ('.' DIGITS)? ([eE] SIGNED_DIGITS)?
   ;
   // Covers plain integers/decimals/exponents, complex numbers ("3j4"),
   // extended-precision integers ("10x"), and rationals ("1r3").

NUMBER
   : FLOATPART ('j' FLOATPART)? ('x' | 'r' DIGITS)?
   | '__'
   | '_'
   ;
   // Generic run of J "symbol" punctuation: this single token stands in
   // for any primitive verb, adverb, or conjunction (and any combination
   // of them written with no intervening space, e.g. "+/" or "-@+/"),
   // rather than a token per named primitive.

fragment SYMBOLCHAR
   : [+\-*%^$#,;.:<>=~|!?[\]{}"@&`/\\]
   ;

VERBOP
   : SYMBOLCHAR+
   ;

fragment NAMESTART
   : [a-zA-Z]
   ;

fragment NAMECHAR
   : [a-zA-Z0-9_]
   ;

NAME
   : NAMESTART NAMECHAR*
   ;
