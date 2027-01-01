/*
BSD License

Copyright (c) 2020, Tom Everett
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

// $antlr-format alignTrailingComments true, columnLimit 150, minEmptyLines 1, maxEmptyLinesToKeep 1, reflowComments false, useTab false
// $antlr-format allowShortRulesOnASingleLine false, allowShortBlocksOnASingleLine true, alignSemicolons hanging, alignColons hanging

grammar focal;

prog
    : statement+ EOF
    ;

statement
    : linenum command
    ;

grpnum
    : INTEGER
    ;

linenum
    : grpnum '.' INTEGER
    ;

command
    : ask
    | do_
    | for_
    | set_
    | quit
    | goto_
    | if_
    | type_
    | return_
    | write_
    | comment
    ;

ask
    : ('ASK' | 'A') askpair (',' askpair)*
    ;

askpair
    : STRING_LITERAL ',' variable (',' variable)*
    ;

do_
    : ('DO' | 'D') ('all' | grpnum | linenum)
    ;

for_
    : ('FOR' | 'F') variable '=' expression ',' expression (',' expression)? ';' command
    ;

quit
    : 'QUIT'
    ;

set_
    : ('SET' | 'S') variable '=' expression (';' command)?
    ;

goto_
    : ('GOTO' | 'G') linenum?
    ;

if_
    : ('IF') expression linenum (',' linenum) (',' linenum) (';' command)?
    ;

type_
    : ('TYPE' | 'T') typeexpression (',' typeexpression)* (';' command)?
    ;

typeexpression
    : expression
    | '!'+
    | '#'+
    | STRING_LITERAL
    | ('%' INTEGER '.' INTEGER)
    ;

return_
    : 'RETURN'
    ;

write_
    : 'WRITE' (grpnum | linenum)?
    ;

comment
    : COMMENT
    ;

expression
    : primary (PLUSMIN primary)*
    ;

primary
    : term (MULOP term)*
    ;

term
    : ('(' expression ')')
    | ('[' expression ']')
    | ('<' expression '>')
    | number
    | variable
    | (variable '(' expression ')')
    | (BUILTIN '(' expression ')')
    ;

// A single-letter variable name (A/D/F/S/G/T) collides with the single-letter
// command-abbreviation keywords, which win the lexer tie as implicit literal
// tokens; accepting those keyword tokens here as well lets them still be used
// as ordinary variable references in expression position.
variable
    : VARIABLE
    | 'A'
    | 'D'
    | 'F'
    | 'S'
    | 'G'
    | 'T'
    ;

number
    : PLUSMIN? EXPNUM
    | mantissa
    ;

mantissa
    : signed_
    | (signed_ '.')
    | ('.' signed_)
    | (signed_ '.' signed_)
    ;

signed_
    : PLUSMIN? INTEGER
    ;

PLUSMIN
    : '+'
    | '-'
    ;

MULOP
    : '*'
    | '/'
    | '^'
    ;

// Must be declared before VARIABLE so a digit run immediately followed by an
// exponent (e.g. "1e10") lexes as one EXPNUM token instead of INTEGER + a
// VARIABLE token that greedily swallows the "e" and the exponent digits.
EXPNUM
    : DIGIT+ ('.' DIGIT+)? [eE] [+-]? DIGIT+
    ;

VARIABLE
    : ALPHA (ALPHA | DIGIT)*
    ;

INTEGER
    : DIGIT+
    ;

ALPHA
    : [A-Za-z]
    ;

DIGIT
    : [0-9]
    ;

BUILTIN
    : 'fsin'
    | 'fcos'
    | 'fexp'
    | 'flog'
    | 'fatn'
    | 'fsqt'
    | 'fabs'
    | 'fsgn'
    | 'fitr'
    | 'fran'
    ;

STRING_LITERAL
    : '"' .*? '"'
    ;

COMMENT
    : 'COMMENT' ~ [\r\n]*
    ;

WS
    : [ \r\n\t]+ -> skip
    ;