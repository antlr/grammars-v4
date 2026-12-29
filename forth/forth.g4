/*
BSD License

Copyright (c) 2025, Tom Everett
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

// A grammar for classic Forth (ANS Forth / Forth-83 style), a stack-based,
// postfix, concatenative language. Forth source is a flat stream of
// whitespace-separated "words"; this grammar gives special treatment only
// to the core definition and control-flow words (": ... ;", "IF/ELSE/THEN",
// "DO/LOOP", "BEGIN/UNTIL/WHILE/REPEAT/AGAIN", "VARIABLE", "CONSTANT",
// "CREATE/DOES>") and treats every other word as a generic call, matching
// the task's intent of not modeling the entire standard vocabulary as
// keywords.

grammar forth;

// $antlr-format alignTrailingComments true, columnLimit 150, minEmptyLines 1, maxEmptyLinesToKeep 1, reflowComments false, useTab false
// $antlr-format allowShortRulesOnASingleLine false, allowShortBlocksOnASingleLine true, alignSemicolons hanging, alignColons hanging

program
    : topLevelItem* EOF
    ;

topLevelItem
    : definition
    | statement
    ;

definition
    : COLON WORD statement* SEMI
    ;

statement
    : ifStatement
    | doLoopStatement
    | beginStatement
    | variableDecl
    | constantDecl
    | createDecl
    | valueDecl
    | numberLiteral
    | stringStatement
    | recurseStatement
    | exitStatement
    | leaveStatement
    | immediateStatement
    | wordCall
    ;

ifStatement
    : IF statement* (ELSE statement*)? THEN
    ;

doLoopStatement
    : (DO | QUESTION_DO) statement* (LOOP | PLUS_LOOP)
    ;

beginStatement
    : BEGIN statement* beginTail
    ;

beginTail
    : UNTIL
    | AGAIN
    | WHILE statement* REPEAT
    ;

variableDecl
    : VARIABLE WORD
    ;

constantDecl
    : CONSTANT WORD
    ;

valueDecl
    : VALUE WORD
    ;

createDecl
    : CREATE WORD (DOES_GT statement*)?
    ;

recurseStatement
    : RECURSE
    ;

exitStatement
    : EXIT
    ;

leaveStatement
    : LEAVE
    ;

immediateStatement
    : IMMEDIATE
    ;

stringStatement
    : DOT_QUOTE_STRING
    | S_QUOTE_STRING
    | C_QUOTE_STRING
    | DOT_PAREN_STRING
    ;

numberLiteral
    : NUMBER
    ;

wordCall
    : WORD
    ;

// Lexer

COLON
    : ':'
    ;

SEMI
    : ';'
    ;

fragment A
    : [aA]
    ;

fragment B
    : [bB]
    ;

fragment C
    : [cC]
    ;

fragment D
    : [dD]
    ;

fragment E
    : [eE]
    ;

fragment F
    : [fF]
    ;

fragment G
    : [gG]
    ;

fragment H
    : [hH]
    ;

fragment I
    : [iI]
    ;

fragment L
    : [lL]
    ;

fragment M
    : [mM]
    ;

fragment N
    : [nN]
    ;

fragment O
    : [oO]
    ;

fragment P
    : [pP]
    ;

fragment R
    : [rR]
    ;

fragment S
    : [sS]
    ;

fragment T
    : [tT]
    ;

fragment U
    : [uU]
    ;

fragment V
    : [vV]
    ;

fragment W
    : [wW]
    ;

fragment X
    : [xX]
    ;

IF
    : I F
    ;

ELSE
    : E L S E
    ;

THEN
    : T H E N
    ;

QUESTION_DO
    : '?' D O
    ;

DO
    : D O
    ;

LOOP
    : L O O P
    ;

PLUS_LOOP
    : '+' L O O P
    ;

BEGIN
    : B E G I N
    ;

UNTIL
    : U N T I L
    ;

WHILE
    : W H I L E
    ;

REPEAT
    : R E P E A T
    ;

AGAIN
    : A G A I N
    ;

VARIABLE
    : V A R I A B L E
    ;

CONSTANT
    : C O N S T A N T
    ;

VALUE
    : V A L U E
    ;

CREATE
    : C R E A T E
    ;

DOES_GT
    : D O E S '>'
    ;

RECURSE
    : R E C U R S E
    ;

EXIT
    : E X I T
    ;

LEAVE
    : L E A V E
    ;

IMMEDIATE
    : I M M E D I A T E
    ;

// '." text"' -- print a literal string
DOT_QUOTE_STRING
    : '."' [ \t] ~["]* '"'
    ;

// 'S" text"' -- push the address/length of a literal string
S_QUOTE_STRING
    : S '"' [ \t] ~["]* '"'
    ;

// 'C" text"' -- push the address of a counted literal string
C_QUOTE_STRING
    : C '"' [ \t] ~["]* '"'
    ;

// '.( text)' -- print a literal string immediately, terminated by ')'
DOT_PAREN_STRING
    : '.(' ~[)]* ')'
    ;

NUMBER
    : '-'? DIGIT+ ('.' DIGIT*)?
    ;

fragment DIGIT
    : [0-9]
    ;

// '\' line comment -- a backslash followed by whitespace, to end of line
LINE_COMMENT
    : '\\' [ \t] ~[\r\n]* -> skip
    ;

// '( text)' paren comment
PAREN_COMMENT
    : '(' [ \t] ~[)]* ')' -> skip
    ;

WS
    : [ \t\r\n]+ -> skip
    ;

// Catch-all: any other maximal run of non-whitespace characters is a
// generic Forth "word" -- a call to a primitive or a user-defined word.
// This intentionally does not special-case the hundreds of standard
// vocabulary words (DUP, SWAP, +, @, ! and so on); they all fall through
// to this rule and are parsed as ordinary calls.
WORD
    : ~[ \t\r\n]+
    ;
