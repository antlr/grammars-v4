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
 * PL/S (Programming Language/Systems) -- IBM's internal systems-programming
 * dialect of PL/I, used to implement OS/360, MVS, and other IBM systems
 * software. This grammar covers a documented subset: standard PL/I-family
 * declarations, control flow and procedures (reused from this repository's
 * pl1/ibm-os-pli grammar's conventions), PL/S's systems-oriented BASED /
 * POINTER storage and bit-string manipulation, and (as a conservative,
 * explicitly-flagged approximation -- see README.md Notes) an inline
 * assembler-statement block and register pseudo-variables.
 *
 * PL/S deliberately has NO high-level I/O statements (no GET/PUT/READ/
 * WRITE/OPEN/CLOSE, no FORMAT, no stream or record I/O) and no general
 * library call mechanism beyond CALL to other PL/S-compiled routines --
 * see README.md for sourcing.
 */
grammar Pls;

program
   : externalProcedure+ EOF
   ;

externalProcedure
   : procedureStatement
   | preprocessorIncludeStatement
   | preprocessorConditionalStatement
   ;

procedureStatement
   : label ':' 'PROC' ('(' parameterList ')')? procedureOption* ';' statement* 'END' label? ';'
   ;

parameterList
   : identifier (',' identifier)*
   ;

procedureOption
   : 'OPTIONS' '(' optionName (',' optionName)* ')'
   | 'RETURNS' '(' attribute+ ')'
   | 'REENTRANT'
   | 'EXTERNAL'
   | 'INTERNAL'
   ;

optionName
   : identifier
   ;

statement
   : labeledStatement
   | declareStatement
   | assignmentStatement
   | ifStatement
   | doStatement
   | selectStatement
   | gotoStatement
   | callStatement
   | returnStatement
   | assemblerStatement
   | preprocessorIncludeStatement
   | preprocessorConditionalStatement
   | procedureStatement
   | nullStatement
   ;

labeledStatement
   : label ':' statement
   ;

nullStatement
   : ';'
   ;

declareStatement
   : ('DECLARE' | 'DCL') declaration (',' declaration)* ';'
   ;

declaration
   : declarationName ('(' dimension (',' dimension)* ')')? attribute*
   | '(' declarationName (',' declarationName)* ')' attribute*
   ;

declarationName
   : identifier
   ;

dimension
   : expression ('REFER' '(' identifier ')')?
   | '*'
   ;

attribute
   : 'BASED' ('(' identifier ')')?
   | 'POINTER'
   | 'OFFSET' ('(' identifier ')')?
   | 'STATIC'
   | 'AUTOMATIC'
   | 'CONTROLLED'
   | 'EXTERNAL'
   | 'INTERNAL'
   | 'ALIGNED'
   | 'UNALIGNED'
   | 'FIXED' ('BINARY' | 'DECIMAL')? ('(' INTEGER_LITERAL (',' INTEGER_LITERAL)? ')')?
   | 'BINARY' ('(' INTEGER_LITERAL ')')?
   | 'DECIMAL' ('(' INTEGER_LITERAL (',' INTEGER_LITERAL)? ')')?
   | 'FLOAT' ('BINARY' | 'DECIMAL')? ('(' INTEGER_LITERAL ')')?
   | 'BIT' ('(' expression ')')? 'ALIGNED'?
   | 'CHARACTER' ('(' expression ')')? 'VARYING'?
   | 'ENTRY' ('(' attribute* ')')?
   | 'LABEL'
   | 'DEFINED' '(' identifier ')'
   | 'INITIAL' '(' initialValue (',' initialValue)* ')'
   ;

initialValue
   : expression
   | '(' INTEGER_LITERAL ')' expression
   ;

assignmentStatement
   : reference (',' reference)* '=' expression ';'
   ;

reference
   : identifier ('(' subscript (',' subscript)* ')')?
   | '*' identifier
   ;

subscript
   : expression
   | '*'
   ;

ifStatement
   : 'IF' expression 'THEN' unit ('ELSE' unit)?
   ;

unit
   : statement
   | doGroup
   ;

doStatement
   : doGroup
   ;

doGroup
   : 'DO' doSpecification? ';' statement* 'END' ';'
   ;

doSpecification
   : identifier '=' doExpression (',' doExpression)*
   | 'WHILE' '(' expression ')'
   | 'UNTIL' '(' expression ')'
   ;

doExpression
   : expression ('TO' expression)? ('BY' expression)?
   | 'REPEAT' '(' expression ')'
   ;

selectStatement
   : 'SELECT' ('(' expression ')')? ';' whenClause+ otherwiseClause? 'END' ';'
   ;

whenClause
   : 'WHEN' '(' expression (',' expression)* ')' unit
   ;

otherwiseClause
   : 'OTHERWISE' unit
   ;

gotoStatement
   : ('GOTO' | 'GO' 'TO') label ';'
   ;

callStatement
   : 'CALL' identifier ('(' (argument (',' argument)*)? ')')? ';'
   ;

argument
   : expression
   ;

returnStatement
   : 'RETURN' ('(' expression ')')? ';'
   ;

/*
 * Inline machine-instruction block and register pseudo-variables.
 *
 * PL/S is documented (secondary sources -- see README.md) as supporting
 * inline assembly and explicit control over register usage, letting
 * systems code drop to machine-level instructions where PL/I-level
 * constructs are not expressive or efficient enough (e.g. SVCs, explicit
 * save-area/register manipulation in interrupt handlers). The exact IBM
 * syntax for this facility could not be verified in this session (see
 * README.md Notes), so this rule is a conservative, generically-shaped
 * approximation: an ASSEMBLER block of semicolon-terminated mnemonic/
 * operand lines, closed by END, with R0-R15 style register references
 * usable as ordinary identifiers in operand position.
 */
assemblerStatement
   : 'ASSEMBLER' ';' assemblerLine* 'END' ';'
   ;

assemblerLine
   : identifier operand (',' operand)* ';'
   | identifier ';'
   ;

operand
   : identifier
   | INTEGER_LITERAL
   | '(' operand ')'
   | ('+' | '-') operand
   ;

preprocessorIncludeStatement
   : '%' 'INCLUDE' identifier ';'
   ;

preprocessorConditionalStatement
   : '%' 'IF' expression '%' 'THEN' preprocessorUnit ('%' 'ELSE' preprocessorUnit)?
   ;

preprocessorUnit
   : statement
   | '%' 'DO' ';' statement* '%' 'END' ';'
   ;

expression
   : unaryExpression (infixOperator unaryExpression)*
   ;

unaryExpression
   : prefixOperator* primaryExpression
   ;

primaryExpression
   : '(' expression ')'
   | builtinFunctionCall
   | functionCall
   | reference
   | constant
   ;

builtinFunctionCall
   : builtinFunctionName '(' (argument (',' argument)*)? ')'
   ;

builtinFunctionName
   : 'SUBSTR'
   | 'LENGTH'
   | 'ADDR'
   | 'BOOL'
   | 'UNSPEC'
   | 'SHR'
   | 'SHL'
   | 'HBOUND'
   | 'LBOUND'
   | 'NULL'
   ;

functionCall
   : identifier '(' (argument (',' argument)*)? ')'
   ;

constant
   : INTEGER_LITERAL
   | FLOAT_LITERAL
   | STRING_LITERAL
   | BIT_LITERAL
   | HEX_LITERAL
   ;

infixOperator
   : '+' | '-' | '*' | '/' | '**' | '||' | '=' | '<' | '>' | '<=' | '>=' | '&' | '|'
   ;

prefixOperator
   : '+' | '-' | '^'
   ;

label
   : IDENTIFIER
   ;

identifier
   : IDENTIFIER
   ;

INTEGER_LITERAL
   : [0-9]+
   ;

FLOAT_LITERAL
   : [0-9]+ '.' [0-9]+ ('E' ('+' | '-')? [0-9]+)?
   ;

BIT_LITERAL
   : '\'' [01]+ '\'' 'B'
   ;

HEX_LITERAL
   : '\'' [0-9A-Fa-f]+ '\'' 'X'
   ;

STRING_LITERAL
   : '\'' ( ~'\'' | '\'\'' )* '\''
   ;

IDENTIFIER
   : [a-zA-Z$#@] [a-zA-Z$#@0-9]*
   ;

COMMENT
   : '/*' .*? '*/' -> skip
   ;

WS
   : [ \t\r\n]+ -> skip
   ;
