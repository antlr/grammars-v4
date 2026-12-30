/*
BSD License

Copyright (c) 2021, Tom Everett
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

grammar angelscript;

// A bare string literal used directly in a parser rule (e.g. '=', '&',
// 'final') creates its own separate implicit token, even when that exact
// string is already one alternative of a named multi-alternative lexer rule
// like these -- the two never get unified, and the implicit token always
// wins lexing for that literal, permanently shadowing the named token's
// corresponding alternative everywhere else in the grammar. The real fix
// (applied throughout this grammar) is for every parser rule that needs one
// of these specific operators/attributes to reference the named token below
// directly instead of repeating the bare literal (see grammar_bugs_found.md's
// "angelscript" entry for the original symptoms this caused).
BITOP
    : '&'
    | '|'
    | '^'
    | '<<'
    | '>>'
    | '>>>'
    ;

ASSIGNOP
    : '='
    | '+='
    | '-='
    | '*='
    | '/='
    | '|='
    | '&='
    | '^='
    | '%='
    | '**='
    | '<<='
    | '>>='
    | '>>>='
    ;

FUNCATTR
    : 'override'
    | 'final'
    | 'explicit'
    | 'property'
    ;

start_
    : script EOF
    ;

script
    : (
        import_
        | enum_
        | typdef
        | class_
        | mixin_
        | interface_
        | funcdef
        | virtprop
        | var_
        | func_
        | namespace
        | ';'
    )+
    ;

class_
    : ('shared' | 'abstract' | FUNCATTR | 'external')* 'class' IDENTIFIER (
        ';'
        | (':' IDENTIFIER (',' IDENTIFIER)*)? '{' (virtprop | func_ | var_ | funcdef)* '}'
    )
    ;

typdef
    : 'typedef' PRIMTYPE IDENTIFIER ';'
    ;

namespace
    : 'namespace' IDENTIFIER '{' script '}'
    ;

func_
    : ('shared' | 'external')* ('private' | 'protected')? (type_ BITOP? | '~')? IDENTIFIER paramlist 'const'? FUNCATTR? (
        ';'
        | statblock
    )
    ;

interface_
    : ('external' | 'shared')* 'interface' IDENTIFIER (
        ';'
        | (':' IDENTIFIER (',' IDENTIFIER)*)? '{' (virtprop | intfmthd)* '}'
    )
    ;

var_
    : ('private' | 'protected')? type_ IDENTIFIER (ASSIGNOP (initlist | expr) | arglist)? (
        ',' IDENTIFIER (ASSIGNOP (initlist | expr) | arglist)?
    )* ';'
    ;

import_
    : 'import' type_ BITOP? IDENTIFIER paramlist FUNCATTR? 'from' LITERAL ';'
    ;

enum_
    : ('shared' | 'external')* 'enum' IDENTIFIER (
        ';'
        | '{' IDENTIFIER (ASSIGNOP expr)? (',' IDENTIFIER (ASSIGNOP expr)?)* '}'
    )
    ;

funcdef
    : ('external' | 'shared')* 'funcdef' type_ BITOP? IDENTIFIER paramlist ';'
    ;

virtprop
    : ('private' | 'protected')? type_ BITOP? IDENTIFIER '{' (
        ('get' | 'set') 'const'? FUNCATTR? (statblock | ';')
    )* '}'
    ;

mixin_
    : 'mixin' class_
    ;

intfmthd
    : type_ BITOP? IDENTIFIER paramlist 'const'? ';'
    ;

statblock
    : '{' (var_ | statement)* '}'
    ;

paramlist
    : '(' (
        VOID
        | type_ typemod IDENTIFIER? (ASSIGNOP expr)? (',' type_ typemod IDENTIFIER? (ASSIGNOP expr)?)*
    )? ')'
    ;

typemod
    : (BITOP ('in' | 'out' | 'inout')?)?
    ;

type_
    : 'const'? scope datatype ('<' type_ (',' type_)* '>')* ('[' ']' | '@' 'const'?)*
    ;

initlist
    : '{' (assign | initlist)? (',' (assign | initlist)?)* '}'
    ;

scope
    : '::'? (IDENTIFIER '::')* (IDENTIFIER ('<' type_ (',' type_)* '>')? '::')?
    ;

datatype
    : IDENTIFIER
    | PRIMTYPE
    | '?'
    | 'auto'
    ;

statement
    : if_
    | for_
    | while_
    | return_
    | statblock
    | break_
    | continue_
    | dowhile
    | switch_
    | exprstat
    | try_
    ;

switch_
    : 'switch' '(' assign ')' '{' case_* '}'
    ;

break_
    : 'break' ';'
    ;

for_
    : 'for' '(' (var_ | exprstat) exprstat (assign (',' assign)*)? ')' statement
    ;

while_
    : 'while' '(' assign ')' statement
    ;

dowhile
    : 'do' statement 'while' '(' assign ')' ';'
    ;

if_
    : 'if' '(' assign ')' statement ('else' statement)?
    ;

continue_
    : 'continue' ';'
    ;

exprstat
    : assign? ';'
    ;

try_
    : 'try' statblock 'catch' statblock
    ;

return_
    : 'return' assign? ';'
    ;

case_
    : ('case' expr | 'default') ':' statement*
    ;

expr
    : exprterm (exprop exprterm)*
    ;

exprterm
    : (EXPRPREOP | PLUS | MINUS)* exprvalue exprpostop*
    | (type_ ASSIGNOP)? initlist
    ;

exprvalue
    : VOID
    | constructcall
    | funccall
    | varaccess
    | cast
    | LITERAL
    | '(' assign ')'
    | lambda_
    ;

constructcall
    : type_ arglist
    ;

exprpostop
    : '.' (funccall | IDENTIFIER)
    | '[' (IDENTIFIER ':')? assign (',' IDENTIFIER? ':' assign)* ']'
    | arglist
    | '++'
    | '--'
    ;

cast
    : 'cast' '<' type_ '>' '(' assign ')'
    ;

lambda_
    : 'function' '(' ((type_ typemod)? IDENTIFIER (',' (type_ typemod)? IDENTIFIER)*)? ')' statblock
    ;

funccall
    : scope IDENTIFIER arglist
    ;

varaccess
    : scope IDENTIFIER
    ;

arglist
    : '(' ((IDENTIFIER ':')? assign (',' (IDENTIFIER ':')? assign)*)? ')'
    ;

assign
    : condition (ASSIGNOP assign)?
    ;

condition
    : expr ('?' assign ':' assign)?
    ;

exprop
    : MATHOP
    | PLUS
    | MINUS
    | COMPOP
    | LOGICOP
    | BITOP
    ;

MATHOP
    : '*'
    | '/'
    | '\''
    | '**'
    ;

COMPOP
    : '=='
    | '!='
    | '<'
    | '<='
    | '>'
    | '>='
    | 'is'
    | '!is'
    ;

LOGICOP
    : '&&'
    | '||'
    | '^^'
    | 'and'
    | 'or'
    | 'xor'
    ;

PRIMTYPE
    : VOID
    | 'int'
    | 'int8'
    | 'int16'
    | 'int32'
    | 'int64'
    | 'uint'
    | 'uint8'
    | 'uint16'
    | 'uint32'
    | 'uint64'
    | 'float'
    | 'double'
    | 'bool'
    ;

EXPRPREOP
    : '!'
    | '++'
    | '--'
    | '~'
    | '@'
    ;

VOID
    : 'void'
    ;

// PLUS/MINUS are their own tokens (not fragments, and not folded into
// MATHOP/EXPRPREOP) so the same '+'/'-' character can be used in both the
// binary (exprop) and prefix/unary (exprterm) positions without a lexer-level
// tie between two different named rules matching identical text -- see
// grammar_bugs_found.md's "angelscript" entry, defect (5).
PLUS
    : '+'
    ;

MINUS
    : '-'
    ;

LITERAL
    : NUMBER
    | STRING
    | BITS
    | 'true'
    | 'false'
    | 'null'
    ;

IDENTIFIER
    : [a-zA-Z_] [a-zA-Z0-9_]*
    ;

NUMBER
    : [0-9] '.' [0-9]+
    ;

STRING
    : '"' ~ '"'* '"'
    | '\'' ~ '\''* '\''
    ;

BITS
    : ('0b' | '0o' | '0d' | '0x' | '0B' | '0O' | '0D' | '0X') [0-9a-z]
    ;

COMMENT
    : '//' ~ [\r\n]* -> skip
    ;

WS
    : [ \r\n\t]+ -> skip
    ;