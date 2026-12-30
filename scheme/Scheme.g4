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

// A syntactic (non-macro-expanding) grammar for R7RS-small Scheme.
// $antlr-format alignTrailingComments true, columnLimit 150, minEmptyLines 1, maxEmptyLinesToKeep 1, reflowComments false, useTab false
// $antlr-format allowShortRulesOnASingleLine false, allowShortBlocksOnASingleLine true, alignSemicolons hanging, alignColons hanging

grammar Scheme;

program
    : expression* EOF
    ;

expression
    : selfEvaluating
    | IDENTIFIER
    | quoteExpr
    | quasiquoteExpr
    | unquoteExpr
    | unquoteSplicingExpr
    | lambdaExpr
    | ifExpr
    | setExpr
    | defineExpr
    | defineRecordTypeExpr
    | defineSyntaxExpr
    | letSyntaxExpr
    | namedLetExpr
    | letExpr
    | letStarExpr
    | letrecExpr
    | letValuesExpr
    | condExpr
    | caseExpr
    | andExpr
    | orExpr
    | whenExpr
    | unlessExpr
    | doExpr
    | beginExpr
    | delayExpr
    | vectorExpr
    | bytevectorExpr
    | list
    ;

selfEvaluating
    : BOOLEAN
    | NUMBER
    | STRING
    | CHARACTER
    ;

datum
    : selfEvaluating
    | IDENTIFIER
    | lp 'quote' datum rp
    | lp 'quasiquote' datum rp
    | lp 'unquote' datum rp
    | lp 'unquote-splicing' datum rp
    | lp datum* ('.' datum)? rp
    | VECTOR_OPEN datum* rp
    | BYTEVECTOR_OPEN NUMBER* rp
    | '\'' datum
    | '`' datum
    | ',' datum
    | ',@' datum
    ;

quoteExpr
    : '\'' datum
    | lp 'quote' datum rp
    ;

quasiquoteExpr
    : '`' datum
    | lp 'quasiquote' datum rp
    ;

unquoteExpr
    : ',' expression
    | lp 'unquote' expression rp
    ;

unquoteSplicingExpr
    : ',@' expression
    | lp 'unquote-splicing' expression rp
    ;

lambdaExpr
    : lp 'lambda' formals body rp
    ;

formals
    : IDENTIFIER
    | lp IDENTIFIER* ('.' IDENTIFIER)? rp
    ;

body
    : expression+
    ;

ifExpr
    : lp 'if' expression expression expression? rp
    ;

setExpr
    : lp 'set!' IDENTIFIER expression rp
    ;

defineExpr
    : lp 'define' IDENTIFIER expression? rp
    | lp 'define' lp IDENTIFIER formals_ rp body rp
    | lp 'define-values' formals expression rp
    ;

formals_
    : IDENTIFIER* ('.' IDENTIFIER)?
    ;

defineRecordTypeExpr
    : lp 'define-record-type' IDENTIFIER datum+ rp
    ;

defineSyntaxExpr
    : lp 'define-syntax' IDENTIFIER expression rp
    ;

letSyntaxExpr
    : lp ('let-syntax' | 'letrec-syntax') syntaxBindingList body rp
    ;

syntaxBindingList
    : lp syntaxBinding* rp
    ;

syntaxBinding
    : lp IDENTIFIER expression rp
    ;

letExpr
    : lp 'let' bindingList body rp
    ;

namedLetExpr
    : lp 'let' IDENTIFIER bindingList body rp
    ;

letStarExpr
    : lp 'let*' bindingList body rp
    ;

letrecExpr
    : lp ('letrec' | 'letrec*') bindingList body rp
    ;

letValuesExpr
    : lp ('let-values' | 'let*-values') valuesBindingList body rp
    ;

valuesBindingList
    : lp valuesBinding* rp
    ;

valuesBinding
    : lp formals expression rp
    ;

bindingList
    : lp binding* rp
    ;

binding
    : lp IDENTIFIER expression? rp
    ;

condExpr
    : lp 'cond' condClause+ rp
    ;

condClause
    : lp 'else' body rp
    | lp expression '=>' expression rp
    | lp expression body? rp
    ;

caseExpr
    : lp 'case' expression caseClause+ rp
    ;

caseClause
    : lp 'else' body rp
    | lp lp datum* rp body rp
    ;

andExpr
    : lp 'and' expression* rp
    ;

orExpr
    : lp 'or' expression* rp
    ;

whenExpr
    : lp 'when' expression body rp
    ;

unlessExpr
    : lp 'unless' expression body rp
    ;

doExpr
    : lp 'do' lp doBinding* rp lp expression body? rp body? rp
    ;

doBinding
    : lp IDENTIFIER expression expression? rp
    ;

beginExpr
    : lp 'begin' body rp
    ;

delayExpr
    : lp ('delay' | 'delay-force' | 'make-promise') expression rp
    ;

vectorExpr
    : VECTOR_OPEN expression* rp
    ;

bytevectorExpr
    : BYTEVECTOR_OPEN NUMBER* rp
    ;

list
    : lp expression* ('.' expression)? rp
    ;

lp
    : '('
    | '['
    ;

rp
    : ')'
    | ']'
    ;

VECTOR_OPEN
    : '#('
    ;

BYTEVECTOR_OPEN
    : '#u8('
    ;

BOOLEAN
    : '#t'
    | '#true'
    | '#f'
    | '#false'
    ;

NUMBER
    : SIGN? DIGIT+ ('.' DIGIT*)? EXPONENT?
    | SIGN? '.' DIGIT+ EXPONENT?
    | SIGN? DIGIT+ '/' DIGIT+
    | NUMBER_PREFIX SIGN? DIGIT+
    ;

fragment NUMBER_PREFIX
    : '#' [bodxBODX]
    | '#' [eiEI]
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

STRING
    : '"' (STRING_ESCAPE | ~["\\])* '"'
    ;

fragment STRING_ESCAPE
    : '\\' .
    ;

CHARACTER
    : '#\\' CHAR_NAME
    | '#\\' .
    ;

fragment CHAR_NAME
    : 'altmode'
    | 'alarm'
    | 'backspace'
    | 'delete'
    | 'escape'
    | 'linefeed'
    | 'newline'
    | 'nul'
    | 'null'
    | 'page'
    | 'return'
    | 'rubout'
    | 'space'
    | 'tab'
    | 'x' HEX_DIGIT+
    ;

fragment HEX_DIGIT
    : [0-9a-fA-F]
    ;

IDENTIFIER
    : INITIAL SUBSEQUENT*
    | '+'
    | '-'
    | '...'
    | '->' SUBSEQUENT*
    | '|' (~[|\\] | '\\' .)* '|'
    ;

fragment INITIAL
    : LETTER
    | SPECIAL_INITIAL
    ;

fragment LETTER
    : [a-zA-Z]
    ;

fragment SPECIAL_INITIAL
    : [!$%&*/:<=>?^_~]
    ;

fragment SUBSEQUENT
    : INITIAL
    | DIGIT
    | SPECIAL_SUBSEQUENT
    ;

fragment SPECIAL_SUBSEQUENT
    : [+\-.@]
    ;

COMMENT
    : ';' ~[\r\n]* -> skip
    ;

BLOCK_COMMENT
    : '#|' .*? '|#' -> skip
    ;

WS
    : [ \t\r\n]+ -> skip
    ;
