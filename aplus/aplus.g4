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

// A grammar for A+, Morgan Stanley's APL-derived array programming
// language (open sourced as aplus-fsf).
//
// References (see aplus/docs/ for local copies):
//  - "The Syntax of A+" tutorial, https://www.metalevel.at/unicapl/Syntax.pdf
//  - A+ Language Reference Manual, chapters "Syntax" and "Control Statements",
//    https://sources.debian.org/src/aplus-fsf/4.22.1-10.1/src/html/APlusRefV2_5.html
//    https://sources.debian.org/src/aplus-fsf/4.22.1-10.1/src/html/APlusRefV2_12.html
//
// Unlike classic APL, A+ was designed to be written with a plain ASCII
// keyboard: every scalar/structural primitive function is an ordinary
// ASCII punctuation character (+ - * % ^ ~ , # ! ? < > = | @ . / \), and
// even assignment is the ASCII underscore rather than a special arrow
// glyph (confirmed by the "assign _ / gets _ / left-arrow _" entries in
// the ASCII-input mapping published alongside the above Syntax.pdf, and
// by the "_name" spelling used for system names throughout the Debian
// reference manual). A+ also has no APL-style unstructured branch
// ("->") -- control flow is expressed with the structured "if", "if
// ... else", "while", "do", and "case" statement forms instead (see the
// "Control Statements" chapter above).
//
// As with this repository's existing array-language grammars (apl, j,
// k), a bare name can denote either a variable or a (first-class,
// user-defined) function; resolving that requires a symbol table and is
// outside the scope of a context-free grammar. This grammar instead
// treats most primitive symbols generically -- as a single token class
// applied monadically or dyadically depending on whether a value
// precedes it -- rather than giving every individual primitive (and
// every graphical-widget-building system function, which are ordinary
// function calls syntactically) its own rule.
//
// Deliberate simplifications (documented rather than silently assumed):
//  - A+'s reference manual allows an embedded underscore inside an
//    ordinary user name (e.g. "a_1c"). Because this grammar also uses a
//    bare underscore as the assignment operator and as the system-name
//    prefix, NAME here does not include underscore; names are plain
//    alphanumeric identifiers. This keeps "x_1" unambiguously "assign 1
//    to x" rather than a single three-character name.
//  - Character constants are modeled with single quotes only. A+ also
//    permits double-quoted character constants, but this grammar uses
//    the (ASCII, confirmed) double quote as the comment marker, matching
//    both the Syntax.pdf tutorial text and the published ASCII-input
//    mapping ("comment \"", "lamp \"").
//  - Negative numeric literals use a leading "~" (this grammar's own
//    ASCII stand-in for A+'s "high minus", which sources render
//    inconsistently); ordinary binary subtraction remains "-".

grammar aplus;

program
   : line* EOF
   ;

line
   : definition
   | systemCommand
   | statementLine
   ;
   // -------------------------------------------------------------------
   // Function and dependency definitions: "header : body".
   // -------------------------------------------------------------------

definition
   : defHeader COLON body NEWLINE?
   ;

defHeader
   : NAME NAME NAME // dyadic:  a fn b
   | NAME NAME // monadic: fn a
   | defTarget LBRACE paramList? RBRACE // general: fn{a;b;c}
   | NAME // niladic / dependency: fn
   ;

defTarget
   : NAME
   | AMP
   ;

paramList
   : NAME? (SEMI NAME?)*
   ;

body
   : statement
   | block
   ;

block
   : LBRACE NEWLINE* statementSeq NEWLINE* RBRACE
   ;
   // A brace-delimited block may span several lines; a bare newline
   // between statements is insignificant there, unlike at the top
   // level (see statementLine), where it terminates the line.

statementSeq
   : statement (NEWLINE* SEMI NEWLINE* statement)*
   ;
   // -------------------------------------------------------------------
   // System commands: "$name ...rest of line"
   // -------------------------------------------------------------------

systemCommand
   : SYSCMDLINE NEWLINE?
   ;
   // -------------------------------------------------------------------
   // Ordinary statement lines.
   // -------------------------------------------------------------------

statementLine
   : (statement (SEMI statement)*)? NEWLINE
   ;

statement
   : target UNDERSCORE statement
   | controlStatement
   | expr
   ;

target
   : NAME index?
   ;
   // -------------------------------------------------------------------
   // Control statements (A+ Reference Manual, "Control Statements").
   // -------------------------------------------------------------------

controlStatement
   : CASE LPAREN expr RPAREN block
   | IF LPAREN expr RPAREN body (ELSE body)?
   | WHILE LPAREN expr RPAREN body
   | expr DO body
   | DO body
   ;
   // -------------------------------------------------------------------
   // Expressions: right-to-left, flat (no precedence between functions).
   // -------------------------------------------------------------------

expr
   : operand (function expr)?
   | function expr
   ;

operand
   : strand
   | braceCall
   | qualifiedName
   | systemName
   | symbolConst
   | nullConst
   | target
   | LPAREN expr (SEMI expr)* RPAREN
   ;

nullConst
   : LPAREN RPAREN
   ;
   // Strand (vector) notation: juxtaposed literal scalars, e.g. "1 2 3".

strand
   : scalar+
   ;

scalar
   : NUMBER
   | CHARLITERAL
   ;

index
   : LBRACKET indexItem (SEMI indexItem)* RBRACKET
   ;

indexItem
   : expr?
   ;

qualifiedName
   : DOT NAME
   | NAME DOT NAME
   ;

systemName
   : UNDERSCORE NAME
   ;

symbolConst
   : SYMBOLCONST
   ;
   // Explicit, brace-delimited function call: f{a;b;c}, f{}, f{;b}, etc.

braceCall
   : braceCallTarget LBRACE argList? RBRACE
   ;

braceCallTarget
   : NAME
   | AMP
   ;

argList
   : arg (SEMI arg)*
   ;

arg
   : expr?
   ;
   // A function used in prefix/infix position, or as an operand to an
   // operator (Rank "@", Reduce/Replicate "/", Scan/Expand "\", and
   // Inner/Outer Product ".").

function
   : primitive
   | NAME
   | qualifiedName
   | execRef
   | LPAREN function RPAREN
   | function DOT function
   | function AT expr
   | function SLASH
   | function BACKSLASH
   ;

execRef
   : AMP NUMBER?
   ;
   // Primitive (scalar and structural) functions. A+ keeps these
   // ambivalent -- the same symbol is monadic or dyadic depending on
   // whether an operand precedes it -- which this grammar does not
   // attempt to distinguish; see the header comment.

primitive
   : PLUS
   | MINUS
   | STAR
   | PERCENT
   | CARET
   | TILDE
   | COMMA
   | HASH
   | BANG
   | QUESTION
   | LT
   | GT
   | EQ
   | PIPE
   | SLASH
   | BACKSLASH
   | AT
   | DOT
   ;
   // -------------------------------------------------------------------
   // Lexer
   // -------------------------------------------------------------------

CASE
   : 'case'
   ;

DO
   : 'do'
   ;

IF
   : 'if'
   ;

ELSE
   : 'else'
   ;

WHILE
   : 'while'
   ;

COMMENT
   : '"' ~ [\r\n]* -> skip
   ;

LPAREN
   : '('
   ;

RPAREN
   : ')'
   ;

LBRACKET
   : '['
   ;

RBRACKET
   : ']'
   ;

LBRACE
   : '{'
   ;

RBRACE
   : '}'
   ;

SEMI
   : ';'
   ;

COLON
   : ':'
   ;

DOT
   : '.'
   ;

UNDERSCORE
   : '_'
   ;

AMP
   : '&'
   ;
   // scalar/structural primitive functions

PLUS
   : '+'
   ;

MINUS
   : '-'
   ;

STAR
   : '*'
   ;

PERCENT
   : '%'
   ;

CARET
   : '^'
   ;

TILDE
   : '~'
   ;

COMMA
   : ','
   ;

HASH
   : '#'
   ;

BANG
   : '!'
   ;

QUESTION
   : '?'
   ;

LT
   : '<'
   ;

GT
   : '>'
   ;

EQ
   : '='
   ;

PIPE
   : '|'
   ;
   // operators

SLASH
   : '/'
   ;

BACKSLASH
   : '\\'
   ;

AT
   : '@'
   ;

fragment DIGITS
   : [0-9]+
   ;

fragment EXPONENT
   : [eE] '-'? DIGITS
   ;

NUMBER
   : '~'? DIGITS ('.' DIGITS)? EXPONENT?
   ;

CHARLITERAL
   : '\'' ('\'\'' | ~ ['\r\n])* '\''
   ;

SYMBOLCONST
   : '`' ([A-Za-z0-9_] | '.')*
   ;

SYSCMDLINE
   : '$' [A-Za-z] ~ [\r\n]*
   ;

NAME
   : [A-Za-z] [A-Za-z0-9]*
   ;

NEWLINE
   : '\r'? '\n'
   ;

WS
   : [ \t]+ -> skip
   ;
