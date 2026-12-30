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

// RPL (Reverse Polish Lisp), the stack-based postfix language used on
// HP's RPN scientific/graphing calculators (HP-28, HP-48, HP-49, HP-50
// series). A grammar entry point is `program`, which is a top-level
// sequence of RPL objects (as would be typed at the calculator's
// command line, or stored as the body of a program).

grammar RPL;

options {
    caseInsensitive = true;
}

// ---------- Parser rules ----------

program
    : object+ EOF
    ;

object
    : rplProgram
    | localBinding
    | ifStatement
    | caseStatement
    | forLoop
    | startLoop
    | whileLoop
    | doLoop
    | list
    | number
    | string
    | quotedName
    | identifier
    ;

// An algebraic/RPL program delimited by << ... >>.
rplProgram
    : LPROG object* RPROG
    ;

// Local variable binding: -> name1 name2 ... << ... >>
localBinding
    : ARROW identifier+ rplProgram
    ;

// IF cond THEN true-branch ELSE false-branch END
ifStatement
    : IF object+ THEN object* (ELSE object*)? END
    ;

// CASE cond1 THEN action1 END cond2 THEN action2 END ... [default] END
caseStatement
    : CASE caseClause+ object* END
    ;

caseClause
    : object+ THEN object* END
    ;

// start end FOR var body (STEP|NEXT)
forLoop
    : FOR identifier object* (STEP | NEXT)
    ;

// start end START body (STEP|NEXT)
startLoop
    : START object* (STEP | NEXT)
    ;

// WHILE cond REPEAT body END
whileLoop
    : WHILE object* REPEAT object* END
    ;

// DO body UNTIL cond END
doLoop
    : DO object* UNTIL object* END
    ;

list
    : LBRACE object* RBRACE
    ;

number
    : NUMBER
    ;

string
    : STRING
    ;

// A quoted "name" object, e.g. 'N' or 'X1' — used to pass an unevaluated
// variable name to words such as STO, RCL, or PURGE.
quotedName
    : QUOTED_NAME
    ;

identifier
    : IDENTIFIER
    ;

// ---------- Lexer rules ----------

LPROG
    : '<<'
    ;

RPROG
    : '>>'
    ;

LBRACE
    : '{'
    ;

RBRACE
    : '}'
    ;

ARROW
    : '->'
    ;

IF
    : 'IF'
    ;

THEN
    : 'THEN'
    ;

ELSE
    : 'ELSE'
    ;

END
    : 'END'
    ;

CASE
    : 'CASE'
    ;

FOR
    : 'FOR'
    ;

START
    : 'START'
    ;

NEXT
    : 'NEXT'
    ;

STEP
    : 'STEP'
    ;

WHILE
    : 'WHILE'
    ;

REPEAT
    : 'REPEAT'
    ;

DO
    : 'DO'
    ;

UNTIL
    : 'UNTIL'
    ;

STRING
    : '"' ( ~["] )* '"'
    ;

QUOTED_NAME
    : '\'' [A-Z_] [A-Z0-9_]* '\''
    ;

NUMBER
    : SIGN? DIGIT+ ('.' DIGIT*)? EXPONENT?
    | SIGN? '.' DIGIT+ EXPONENT?
    ;

fragment EXPONENT
    : [e] SIGN? DIGIT+
    ;

fragment SIGN
    : [+-]
    ;

fragment DIGIT
    : [0-9]
    ;

// Identifiers cover variable/global names, program (command) names such
// as DUP, SWAP, DROP, ROT, OVER, SIN, COS, and the arithmetic/comparison/
// logical operators, all of which are simple RPL "objects" pushed onto
// (or acting on) the stack.
IDENTIFIER
    : OP_CHAR+
    | [A-Z_] [A-Z0-9_?!]*
    ;

fragment OP_CHAR
    : [+\-*/^=#<>!]
    ;

WS
    : [ \t\r\n]+ -> skip
    ;

COMMENT
    : '@' ~[\r\n]* -> skip
    ;
