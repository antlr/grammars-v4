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

// A best-effort grammar for a practical subset of CA-Clipper (classic,
// pre-Harbour xBase/dBase-compatible compiled language, roughly the
// CA-Clipper 5.2/5.3 dialect). It covers the common, fixed core of
// everyday .prg source: FUNCTION/PROCEDURE declarations terminated with
// RETURN, memory-variable declarations (LOCAL/STATIC/PRIVATE/PUBLIC),
// the classic control-flow commands (IF/ELSEIF/ELSE/ENDIF,
// DO WHILE/ENDDO, FOR/NEXT, DO CASE/CASE/OTHERWISE/ENDCASE), the usual
// database commands (USE, GO/GOTO, SEEK, SKIP, APPEND BLANK, REPLACE,
// CLOSE), the `?`/`??` print commands, the expression language
// (assignment, arithmetic/relational/logical operators, the macro
// substitution operator `&`, array literals, and code blocks), and
// string/date/logical literals. Keywords are matched in the conventional
// uppercase style used in CA-Clipper source.
//
// This grammar deliberately does not attempt the full CA-Clipper
// preprocessor (#define/#command/#translate, .ch header expansion) --
// see the "Notes" section of README.md for the exact scope.
grammar clipper;

program
    : topLevel* EOF
    ;

topLevel
    : functionDecl
    | statement
    ;

functionDecl
    : ('FUNCTION' | 'PROCEDURE') IDENTIFIER ('(' paramList? ')')?
      statement*
    ;

paramList
    : IDENTIFIER (',' IDENTIFIER)*
    ;

statement
    : declStmt
    | ifStmt
    | doWhileStmt
    | forStmt
    | doCaseStmt
    | useStmt
    | goStmt
    | seekStmt
    | skipStmt
    | appendStmt
    | replaceStmt
    | closeStmt
    | printStmt
    | returnStmt
    | exitStmt
    | loopStmt
    | exprStmt
    ;

declStmt
    : ('LOCAL' | 'STATIC' | 'PRIVATE' | 'PUBLIC') declItem (',' declItem)*
    ;

declItem
    : IDENTIFIER ('[' expression (',' expression)* ']')? (':=' expression)?
    ;

ifStmt
    : 'IF' expression statement*
      ('ELSEIF' expression statement*)*
      ('ELSE' statement*)?
      'ENDIF'
    ;

doWhileStmt
    : 'DO' 'WHILE' expression statement* ('ENDDO' | 'END')
    ;

forStmt
    : 'FOR' IDENTIFIER ':=' expression 'TO' expression ('STEP' expression)?
      statement*
      ('NEXT' | 'END')
    ;

doCaseStmt
    : 'DO' 'CASE'
      ('CASE' expression statement*)*
      ('OTHERWISE' statement*)?
      'ENDCASE'
    ;

useStmt
    : 'USE' IDENTIFIER
      ('ALIAS' IDENTIFIER)?
      ('INDEX' IDENTIFIER (',' IDENTIFIER)*)?
      ('SHARED' | 'EXCLUSIVE')?
      ('NEW')?
    ;

goStmt
    : ('GO' | 'GOTO') ('TOP' | 'BOTTOM' | expression)
    ;

seekStmt
    : 'SEEK' expression ('SOFTSEEK')?
    ;

skipStmt
    : 'SKIP' expression?
    ;

appendStmt
    : 'APPEND' 'BLANK'
    ;

replaceStmt
    : 'REPLACE' replaceItem (',' replaceItem)*
    ;

replaceItem
    : IDENTIFIER 'WITH' expression
    ;

closeStmt
    : 'CLOSE' (IDENTIFIER | 'ALL')?
    ;

printStmt
    : ('?' | '??') (expression (',' expression)*)?
    ;

returnStmt
    : 'RETURN' expression?
    ;

exitStmt
    : 'EXIT'
    ;

loopStmt
    : 'LOOP'
    ;

exprStmt
    : expression
    ;

expression
    : postfixExpr ':=' expression                                                 # assignExpr
    | expression op=('++' | '--')                                                 # postIncDecExpr
    | '-' expression                                                               # unaryMinusExpr
    | ('NOT' | '.NOT.') expression                                                 # notExpr
    | expression op=('*' | '/' | '%') expression                                   # mulExpr
    | expression op=('+' | '-') expression                                         # addExpr
    | expression op=('<=' | '>=' | '<>' | '==' | '<' | '>' | '=' | '#') expression  # relExpr
    | expression ('AND' | '.AND.') expression                                      # andExpr
    | expression ('OR' | '.OR.') expression                                        # orExpr
    | postfixExpr                                                                  # postfixExprAlt
    ;

postfixExpr
    : primary postfixOp*
    ;

postfixOp
    : ':' IDENTIFIER ('(' argList? ')')?
    | '(' argList? ')'
    | '[' expression (',' expression)* ']'
    ;

argList
    : expression (',' expression)*
    ;

primary
    : IDENTIFIER
    | NUMBER
    | STRING
    | DATE_LITERAL
    | logical
    | 'NIL'
    | macroExpr
    | codeBlock
    | arrayLiteral
    | '(' expression ')'
    ;

macroExpr
    : '&' IDENTIFIER
    | '&' '(' expression ')'
    ;

logical
    : '.T.'
    | '.F.'
    | '.Y.'
    | '.N.'
    | '.TRUE.'
    | '.FALSE.'
    ;

codeBlock
    : '{' '|' (IDENTIFIER (',' IDENTIFIER)*)? '|' (expression (',' expression)*)? '}'
    ;

arrayLiteral
    : '{' (expression (',' expression)*)? '}'
    ;

IDENTIFIER
    : [a-zA-Z_] [a-zA-Z0-9_]*
    ;

NUMBER
    : [0-9]+ ('.' [0-9]+)?
    ;

STRING
    : '"' (~["\r\n])* '"'
    | '\'' (~['\r\n])* '\''
    ;

// Extended date literal syntax, e.g. {^2026-12-29} or {^2026/12/29}.
DATE_LITERAL
    : '{^' [0-9] [0-9] [0-9] [0-9] ('-' | '/') [0-9] [0-9] ('-' | '/') [0-9] [0-9] '}'
    ;

// `//` end-of-line comment.
LINE_COMMENT
    : '//' ~[\r\n]* -> skip
    ;

// `&&` end-of-line comment. Note this is unrelated to the macro operator
// `&`; CA-Clipper uses `.AND.` for logical AND, so `&&` is unambiguous.
AMP_COMMENT
    : '&&' ~[\r\n]* -> skip
    ;

// `*` full-line comment, legal only as the first non-blank token of a
// line (the classic dBase/Clipper convention). This rule requires an
// actual preceding newline, so it does not fire for `*` used as the
// multiplication operator mid-line; it also does not recognize a `*`
// comment on the very first line of a file (no preceding newline exists
// there) -- start such a file with a `//` comment instead.
// The preceding line terminator is matched as `\r\n`, `\r`, or `\n` (not
// just a single [\r\n] char) so this rule still wins over WS by maximal
// munch on CRLF-terminated (Windows-checked-out) files -- with only a
// single [\r\n], WS's `[ \t\r\n]+` consumes the whole CRLF pair first,
// leaving a bare `*` to lex as the multiplication operator instead.
STAR_COMMENT
    : ('\r' '\n'? | '\n') [ \t]* '*' ~[\r\n]* -> skip
    ;

WS
    : [ \t\r\n]+ -> skip
    ;
