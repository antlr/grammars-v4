/*
[The "BSD licence"]
Copyright (c) 2012 Tom Everett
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

lexer grammar SnobolLexer;

// At the start of each line (including the very first line of the file), only a small
// set of tokens can legitimately appear first (see the `line` parser rule): a bare STRING
// (label or subject), AMP (subject with no label), COLON (goto-only line), END, COMMENT,
// or EOL (blank line). This mode-based split resolves the COMMENT ('*' at column 1) vs.
// TIMES ('*' as multiplication) ambiguity purely at the grammar level -- portable across
// every ANTLR4 target, unlike a custom `@lexer::members` action (which is raw target-specific
// code and breaks every non-Java/C# target).
WS
    : (' ' | '\t')+ -> skip
    ;

COMMENT
    : '*' ~[\r\n]* -> mode(Body)
    ;

AMP
    : '&' -> mode(Body)
    ;

COLON
    : ':' -> mode(Body)
    ;

END
    : 'END' -> mode(Body)
    ;

STRING
    : ('a' .. 'z' | 'A' .. 'Z') ('0' .. '9' | 'a' .. 'z' | 'A' .. 'Z')* -> mode(Body)
    ;

EOL
    : [\r\n]+
    ;

mode Body;

B_WS
    : (' ' | '\t')+ -> skip
    ;

COMMA
    : ','
    ;

LPAREN
    : '('
    ;

RPAREN
    : ')'
    ;

B_AMP
    : '&' -> type(AMP)
    ;

PLUS
    : '+'
    ;

MINUS
    : '-'
    ;

TIMES
    : '*'
    ;

DIV
    : '/'
    ;

POW
    : '^'
    ;

EQ
    : '='
    ;

B_COLON
    : ':' -> type(COLON)
    ;

B_END
    : 'END' -> type(END)
    ;

LBRACK
    : '['
    ;

RBRACK
    : ']'
    ;

// Keyword tokens for command/function calls and the transfer-type prefix. Declared before
// B_STRING so they win the tie-break against the generic identifier rule, matching this
// grammar's original combined-grammar behavior (where these appeared as bare string literals
// in the parser, earlier in the file than STRING, and so won ties the same way).
K_IDENT
    : 'ident'
    ;

K_DIFFER
    : 'differ'
    ;

K_EQ
    : 'eq'
    ;

K_NE
    : 'ne'
    ;

K_GE
    : 'ge'
    ;

K_GT
    : 'gt'
    ;

K_LE
    : 'le'
    ;

K_LT
    : 'lt'
    ;

K_INTEGER
    : 'integer'
    ;

K_LGT
    : 'lgt'
    ;

K_ATAN
    : 'atan'
    ;

K_CHOP
    : 'chop'
    ;

K_COS
    : 'cos'
    ;

K_EXP
    : 'exp'
    ;

K_LN
    : 'ln'
    ;

K_REMDR
    : 'remdr'
    ;

K_SIN
    : 'sin'
    ;

K_TAN
    : 'tan'
    ;

K_DUPL
    : 'dupl'
    ;

K_REVERSE
    : 'reverse'
    ;

K_DATE
    : 'date'
    ;

K_REPLACE
    : 'replace'
    ;

K_SIZE
    : 'size'
    ;

K_TRIM
    : 'trim'
    ;

K_ARRAY
    : 'array'
    ;

K_CONVERT
    : 'convert'
    ;

K_TABLE
    : 'table'
    ;

K_SORT
    : 'sort'
    ;

K_BREAK
    : 'break'
    ;

K_F
    : 'f'
    ;

K_CAPF
    : 'F'
    ;

K_S
    : 's'
    ;

K_CAPS
    : 'S'
    ;

STRINGLITERAL1
    : '"' ~ ["\r\n]* '"'
    ;

STRINGLITERAL2
    : '\'' ~['\r\n]* '\''
    ;

B_STRING
    : ('a' .. 'z' | 'A' .. 'Z') ('0' .. '9' | 'a' .. 'z' | 'A' .. 'Z')* -> type(STRING)
    ;

INTEGER
    : ('+' | '-')? ('0' .. '9')+
    ;

REAL
    : ('+' | '-')? ('0' .. '9')+ ('.' ('0' .. '9')+)? (('e' | 'E') REAL)*
    ;

fragment A
    : ('a' | 'A')
    ;

fragment B
    : ('b' | 'B')
    ;

fragment C
    : ('c' | 'C')
    ;

fragment D
    : ('d' | 'D')
    ;

fragment E
    : ('e' | 'E')
    ;

fragment F
    : ('f' | 'F')
    ;

fragment G
    : ('g' | 'G')
    ;

fragment H
    : ('h' | 'H')
    ;

fragment I
    : ('i' | 'I')
    ;

fragment J
    : ('j' | 'J')
    ;

fragment K
    : ('k' | 'K')
    ;

fragment L
    : ('l' | 'L')
    ;

fragment M
    : ('m' | 'M')
    ;

fragment N
    : ('n' | 'N')
    ;

fragment O
    : ('o' | 'O')
    ;

fragment P
    : ('p' | 'P')
    ;

fragment Q
    : ('q' | 'Q')
    ;

fragment R
    : ('r' | 'R')
    ;

fragment S
    : ('s' | 'S')
    ;

fragment T
    : ('t' | 'T')
    ;

fragment U
    : ('u' | 'U')
    ;

fragment V
    : ('v' | 'V')
    ;

fragment W
    : ('w' | 'W')
    ;

fragment X
    : ('x' | 'X')
    ;

fragment Y
    : ('y' | 'Y')
    ;

fragment Z
    : ('z' | 'Z')
    ;

B_EOL
    : [\r\n]+ -> type(EOL), mode(DEFAULT_MODE)
    ;
