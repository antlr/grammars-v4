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

/*
* INTERCAL, targeting the C-INTERCAL dialect (Eric S. Raymond / Louis Howell's
* reimplementation of the original 1972 Woods & Lyon INTERCAL-72 reference
* manual), which adds computed COME FROM and accepts plain decimal numerals
* instead of requiring English number-words.
*
* http://www.muppetlabs.com/~breadbox/intercal-man/
* https://en.wikipedia.org/wiki/INTERCAL
* https://esolangs.org/wiki/INTERCAL
*/
grammar intercal;

program
   : NEWLINE* (line NEWLINE+)* line? EOF
   ;

line
   : label? statement probability?
   ;

label
   : LPAREN NUMBER RPAREN
   ;

probability
   : PERCENT NUMBER
   ;

statement
   : prefix? (
      abstainStatement
      | assignmentStatement
      | comeFromStatement
      | forgetStatement
      | giveUpStatement
      | nextStatement
      | readOutStatement
      | reinstateStatement
      | resumeStatement
      | writeInStatement
   )
   ;

prefix
   : PLEASE DO?
   | DO
   ;

assignmentStatement
   : variable ARROW expression
   ;

readOutStatement
   : READ OUT variableList
   ;

writeInStatement
   : WRITE IN variableList
   ;

nextStatement
   : label NEXT
   ;

resumeStatement
   : RESUME expression
   ;

forgetStatement
   : FORGET expression
   ;

giveUpStatement
   : GIVE UP
   ;

abstainStatement
   : ABSTAIN FROM abstainable
   ;

reinstateStatement
   : REINSTATE abstainable
   ;

abstainable
   : gerund (PLUS gerund)*
   | label
   ;

comeFromStatement
   : COME FROM (label | expression)
   ;

gerund
   : ABSTAINING
   | CALCULATING
   | COMINGFROM
   | FORGETTING
   | NEXTING
   | READINGOUT
   | REINSTATING
   | RESUMING
   | STASHING
   | RETRIEVING
   | WRITINGIN
   ;

variableList
   : variable (PLUS? variable)*
   ;

expression
   : unary (binaryOp unary)*
   ;

binaryOp
   : MINGLE
   | SELECT
   ;

unary
   : NOT? operand
   ;

operand
   : constant
   | variable
   | sparkExpression
   ;

sparkExpression
   : SPARK expression SPARK
   ;

constant
   : HASH NUMBER
   ;

variable
   : SPOT NUMBER
   | TWOSPOT NUMBER
   | TAIL NUMBER
   | HYBRID NUMBER
   ;

PLEASE
   : 'PLEASE'
   ;

DO
   : 'DO'
   ;

NOT
   : 'NOT' | 'N\'T'
   ;

READ
   : 'READ'
   ;

OUT
   : 'OUT'
   ;

WRITE
   : 'WRITE'
   ;

IN
   : 'IN'
   ;

NEXT
   : 'NEXT'
   ;

RESUME
   : 'RESUME'
   ;

FORGET
   : 'FORGET'
   ;

GIVE
   : 'GIVE'
   ;

UP
   : 'UP'
   ;

ABSTAIN
   : 'ABSTAIN'
   ;

REINSTATE
   : 'REINSTATE'
   ;

FROM
   : 'FROM'
   ;

COME
   : 'COME'
   ;

STASH
   : 'STASH'
   ;

RETRIEVE
   : 'RETRIEVE'
   ;

ABSTAINING
   : 'ABSTAINING'
   ;

CALCULATING
   : 'CALCULATING'
   ;

COMINGFROM
   : 'COMING' [ \t]+ 'FROM'
   ;

FORGETTING
   : 'FORGETTING'
   ;

NEXTING
   : 'NEXTING'
   ;

READINGOUT
   : 'READING' [ \t]+ 'OUT'
   ;

REINSTATING
   : 'REINSTATING'
   ;

RESUMING
   : 'RESUMING'
   ;

STASHING
   : 'STASHING'
   ;

RETRIEVING
   : 'RETRIEVING'
   ;

WRITINGIN
   : 'WRITING' [ \t]+ 'IN'
   ;

ARROW
   : '<-'
   ;

MINGLE
   : '$'
   ;

SELECT
   : '~'
   ;

SPARK
   : '\''
   ;

HASH
   : '#'
   ;

SPOT
   : '.'
   ;

TWOSPOT
   : ':'
   ;

TAIL
   : ','
   ;

HYBRID
   : ';'
   ;

LPAREN
   : '('
   ;

RPAREN
   : ')'
   ;

PERCENT
   : '%'
   ;

PLUS
   : '+'
   ;

NUMBER
   : [0-9]+
   ;

NEWLINE
   : '\r'? '\n'
   ;

WS
   : [ \t]+ -> skip
   ;

COMMENT
   : 'NOTE' ~[\r\n]* -> skip
   ;
