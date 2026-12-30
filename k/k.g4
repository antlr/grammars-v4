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

// A grammar for K, Arthur Whitney's terse ASCII array-processing language
// (first released ~1993; the common ancestor of kdb/kdb+'s "q" language).
// Like this repository's sibling "apl" and "j" grammars for the same
// family of languages, this grammar does not attempt to fully resolve K's
// context-sensitive parsing rules. In particular:
//
//  - Whether a bare name denotes a noun (value), verb (function), adverb,
//    or conjunction is resolved by the interpreter from how the name was
//    last assigned, not from its spelling. This grammar does not model
//    that resolution, nor K's precedence-free, strictly-right-to-left
//    evaluation order -- both are semantic, not syntactic, concerns.
//  - K's single-character primitive verbs/adverbs (e.g. "+", "-", "!",
//    "#", "@", ",", "%", "/", "\", "'", and combinations like "+/", "':",
//    "-/:") are lexed generically as a single VERBOP token per maximal
//    run of "symbol" punctuation, rather than enumerating every named
//    primitive and its monadic/dyadic valence individually.
//  - A comment runs from a "/" to end of line. Consistent with real K's
//    own ambiguity between "/" the comment marker and "/" the over/each
//    adverb, this grammar resolves it lexically: a "/" that is not
//    already absorbed into a longer run of symbol characters (i.e. one
//    immediately preceded, with no space, by another primitive symbol
//    such as the "+" in "+/") always starts a comment to end of line.
//    This matches the common idiom of writing adverbs directly against a
//    primitive symbol (e.g. "+/", "-':") and writing comments either on
//    their own line or after at least one space, but it means a "/" or
//    "\" adverb suffixed directly onto a *name* with no space (e.g.
//    "f/x" for "over f applied to x") is lexed as a trailing comment
//    instead of an adverb. Real K idiom almost always attaches such
//    adverbs to a primitive symbol or a parenthesized expression instead
//    (e.g. "(+/)x"), which this grammar does handle correctly.
//  - Dictionaries have no dedicated literal syntax in K: a dictionary is
//    simply the dyadic application of "!" between a key list and a value
//    list (e.g. "`a`b`c!1 2 3"), which this grammar already accepts as
//    ordinary verb application -- no separate grammar rule is needed.
//  - Negative-number literals ("-5") and the dyadic "-" (subtract) verb
//    are genuinely ambiguous in K's own lexical grammar without
//    whitespace to disambiguate; this grammar follows real K practice:
//    a "-" immediately followed by a digit with no space forms a
//    negative-number literal ("x-5" is the two-element list (x;-5)), so
//    subtraction must be written with a space before the value
//    ("x - 5" or "x -5" is still ambiguous the same way, hence most K
//    style writes "x-y" for subtraction only when y is itself a name or
//    parenthesized expression, not a bare numeral).
//
// References:
//  - KX Systems, "K Reference Manual" (K3, 1998) --
//    https://archive.org/download/kmanuals/kreflite.pdf
//  - oK Manual (John Earnest's open-source K6 implementation) --
//    https://github.com/JohnEarnest/ok/blob/gh-pages/docs/Manual.md
//  - Apter, Quill & Shasha, "k tutorial" (Shakti k) --
//    https://cs.nyu.edu/~shasha/papers/ktut.html

grammar k;

program
   : (sentence? NEWLINE)* sentence? EOF
   ;
   // -------------------------------------------------------------------
   // A sentence is either an assignment or a bare expression evaluated
   // for its own sake. Assignment uses ":" (which, inside a lambda body,
   // assigns a local) or "::" (which assigns a global / escapes to the
   // enclosing scope from within a lambda). The optional bracketed index
   // on the left-hand side covers "amend" assignment, e.g. "x[1]:5".
   // -------------------------------------------------------------------

sentence
   : assignment
   | expression
   ;

assignment
   : NAME (LBRACKET argList? RBRACKET)? (ASSIGNLOCAL | ASSIGNGLOBAL) expression
   ;
   // -------------------------------------------------------------------
   // Expressions: a flat sequence of terms, exactly as this repository's
   // "j" grammar handles J for the same reason (see the note at the top
   // of this file). This accepts monadic/dyadic verb application, noun
   // strands formed by juxtaposition (e.g. "1 2 3", "`a`b`c"), bracketed
   // application/indexing (e.g. "f[x;y]", "l[0]", "$[c;t;e]"), and
   // adverb-modified verbs (e.g. "+/", "+\:") uniformly.
   // -------------------------------------------------------------------

expression
   : expressionTerm+
   ;

expressionTerm
   : NUMBER
   | STRING
   | SYMBOL
   | NAME
   | VERBOP
   | ASSIGNLOCAL
   | ASSIGNGLOBAL
   | lambda
   | LPAREN exprItems? RPAREN
   | LBRACKET argList? RBRACKET
   ;
   // -------------------------------------------------------------------
   // Parenthesized list literal / grouping: "(x)" groups a single
   // expression; "(a;b;c)" is a 3-item list; items may be elided
   // (e.g. "(a;;c)") as K itself allows.
   // -------------------------------------------------------------------

exprItems
   : expression? (SEMI expression?)*
   ;

argList
   : expression? (SEMI expression?)*
   ;
   // -------------------------------------------------------------------
   // Lambda ("dfn"): "{body}" with implicit parameters x/y/z, or
   // "{[params] body}" with an explicit parameter list. The body is a
   // sequence of sentences separated by ";" and/or newlines.
   // -------------------------------------------------------------------

lambda
   : LBRACE NEWLINE* paramList? NEWLINE* lambdaBody? NEWLINE* RBRACE
   ;

paramList
   : LBRACKET NAME (SEMI NAME)* RBRACKET
   ;

lambdaBody
   : sentence? ((SEMI | NEWLINE+) sentence?)*
   ;
   // -------------------------------------------------------------------
   // Lexer
   // -------------------------------------------------------------------
   // A "/" not already absorbed into a longer primitive-symbol run (see
   // the top-of-file note) starts a comment to end of line.

COMMENT
   : '/' ~ [\r\n]* -> skip
   ;

WS
   : [ \t]+ -> skip
   ;

NEWLINE
   : '\r'? '\n'
   ;

ASSIGNGLOBAL
   : '::'
   ;

ASSIGNLOCAL
   : ':'
   ;

LPAREN
   : '('
   ;

RPAREN
   : ')'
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

SEMI
   : ';'
   ;

STRING
   : '"' ('\\' . | ~ ["\\\r\n])* '"'
   ;
   // Symbol atom, e.g. "`a", "`abc.def", or the bare null symbol "`".
   // A run of symbol atoms with no space between them (e.g. "`a`b`c")
   // lexes as several SYMBOL tokens, forming a strand just like a run of
   // juxtaposed numbers does.

SYMBOL
   : '`' NAMECHAR*
   ;

fragment DIGITS
   : [0-9]+
   ;
   // A leading "-" forms a negative-number literal only when directly
   // against the digit (see the top-of-file note on why this mirrors
   // real K lexing, rather than being a simplification of it).

fragment SIGNED_DIGITS
   : '-'? DIGITS
   ;

fragment FLOATPART
   : SIGNED_DIGITS ('.' DIGITS)? ([eE] SIGNED_DIGITS)?
   ;
   // Covers plain integers, decimals, and scientific notation. K's null
   // ("0N"/"0n") and infinity ("0w"/"-0w") atoms are ordinary NAME-shaped
   // tokens here (digit followed by a letter), which this grammar does
   // not special-case -- they parse as a NUMBER "0" immediately followed
   // by a NAME term ("N"/"n"/"w"), which is an acceptable approximation
   // given this grammar's generic, non-exhaustive treatment of
   // primitives.

NUMBER
   : FLOATPART
   ;
   // Generic run of K "symbol" punctuation: this single token stands in
   // for any primitive verb, adverb, or combination of them written with
   // no intervening space (e.g. "+/", "-':", "~:"), rather than a token
   // per named primitive. "/" and "\" are included here so that an
   // adverb directly suffixed onto a primitive symbol (e.g. "+/") lexes
   // as one token; see the top-of-file note for why a "/" or "\" that is
   // NOT directly against a preceding symbol character is instead
   // matched by COMMENT above.

fragment SYMBOLCHAR
   : [+\-*%!&|<>=~,#^?@.\\/']
   ;

VERBOP
   : SYMBOLCHAR+
   ;
   // Names may be namespaced with a single leading "." (e.g. ".z.d" for
   // a system variable); multi-segment dotted names beyond that leading
   // dot are out of scope for this grammar.

fragment NAMESTART
   : [a-zA-Z]
   ;

fragment NAMECHAR
   : [a-zA-Z0-9_.]
   ;

NAME
   : '.'? NAMESTART NAMECHAR*
   ;
