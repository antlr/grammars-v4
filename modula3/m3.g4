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
Grammar for Modula-3 (1989), based on the syntax summary in the
Modula-3 language report ("Systems Programming with Modula-3",
Nelson ed., and the later "Modula-3 Language Definition" by Harbison).
*/

grammar m3;

// ==========================================================================
// Compilation units
// ==========================================================================

compilationUnit
    : UNSAFE? (interfaceUnit | moduleUnit) EOF
    ;

interfaceUnit
    : genericInstantiationInterface
    | genericInterfaceDecl
    | interfaceDecl
    ;

interfaceDecl
    : INTERFACE ident ';' importClause* interfaceBody* END ident '.'
    ;

genericInterfaceDecl
    : GENERIC INTERFACE ident '(' identList ')' ';' importClause* interfaceBody* END ident '.'
    ;

genericInstantiationInterface
    : INTERFACE ident '=' ident '(' identList? ')' END ident '.'
    ;

moduleUnit
    : genericInstantiationModule
    | genericModuleDecl
    | moduleDecl
    ;

moduleDecl
    : MODULE ident exportsClause? ';' importClause* block ident '.'
    ;

genericModuleDecl
    : GENERIC MODULE ident '(' identList ')' ';' importClause* block ident '.'
    ;

genericInstantiationModule
    : MODULE ident exportsClause? '=' ident '(' identList? ')' END ident '.'
    ;

exportsClause
    : EXPORTS identList
    ;

importClause
    : IMPORT importItem (',' importItem)* ';'
    | FROM ident IMPORT identList ';'
    ;

importItem
    : ident (AS ident)?
    ;

interfaceBody
    : declaration
    ;

block
    : declaration* (BEGIN statementSequence)? END
    ;

declaration
    : CONST (constDecl ';')+
    | TYPE (typeDecl ';')+
    | VAR (varDecl ';')+
    | EXCEPTION (exceptionDecl ';')+
    | procedureDecl ';'
    | revelation ';'
    ;

constDecl
    : ident (':' type_)? '=' expr
    ;

typeDecl
    : ident (('=' | '<:') type_)?
    ;

revelation
    : REVEAL qualident ('<:' | '=') type_
    ;

varDecl
    : identList (':' type_)? (':=' expr)?
    ;

exceptionDecl
    : ident ('(' type_ ')')?
    ;

procedureDecl
    : procedureHeader ('=' block ident)?
    ;

procedureHeader
    : PROCEDURE ident '(' formalsList? ')' (':' type_)? raisesClause?
    ;

formalsList
    : formal (';' formal)*
    ;

formal
    : (VAR | READONLY)? identList (':' type_)? (':=' expr)?
    ;

raisesClause
    : RAISES '{' (ANY | identList)? '}'
    ;

// ==========================================================================
// Types
// ==========================================================================

type_
    : namedType
    | arrayType
    | objectType
    | packedType
    | enumType
    | procedureType
    | recordType
    | refType
    | setType
    | subrangeType
    | '(' type_ ')'
    ;

namedType
    : qualident
    ;

arrayType
    : ARRAY typeList? OF type_
    ;

typeList
    : type_ (',' type_)*
    ;

packedType
    : BITS expr FOR type_
    ;

enumType
    : '{' identList? '}'
    ;

objectType
    : namedType? (BRANDED STRING?)? OBJECT fieldDecl* (METHODS methodDecl*)? (OVERRIDES overrideDecl*)? END
    ;

fieldDecl
    : identList (':' type_)? (':=' expr)? ';'
    ;

methodDecl
    : ident '(' formalsList? ')' (':' type_)? raisesClause? (':=' ident)? ';'
    ;

overrideDecl
    : ident ':=' ident ';'
    ;

procedureType
    : PROCEDURE '(' formalsList? ')' (':' type_)? raisesClause?
    ;

recordType
    : (BRANDED STRING?)? RECORD (fieldDecl)* END
    ;

refType
    : UNTRACED? REF type_
    ;

setType
    : SET OF type_
    ;

subrangeType
    : '[' expr '..' expr ']'
    ;

// ==========================================================================
// Statements
// ==========================================================================

statementSequence
    : statement (';' statement)*
    ;

statement
    : (
        assignmentOrCall
        | ifStatement
        | caseStatement
        | whileStatement
        | repeatStatement
        | loopStatement
        | forStatement
        | withStatement
        | typecaseStatement
        | tryStatement
        | lockStatement
        | evalStatement
        | raiseStatement
        | RETURN expr?
        | EXIT
    )?
    ;

assignmentOrCall
    : designator (':=' expr)?
    ;

evalStatement
    : EVAL expr
    ;

raiseStatement
    : RAISE qualident actualParameters?
    ;

ifStatement
    : IF expr THEN statementSequence (ELSIF expr THEN statementSequence)* (
        ELSE statementSequence
    )? END
    ;

caseStatement
    : CASE expr OF '|'? caseArm ('|' caseArm)* (ELSE statementSequence)? END
    ;

caseArm
    : caseLabelList ':' statementSequence
    ;

caseLabelList
    : caseLabel (',' caseLabel)*
    ;

caseLabel
    : expr ('..' expr)?
    ;

whileStatement
    : WHILE expr DO statementSequence END
    ;

repeatStatement
    : REPEAT statementSequence UNTIL expr
    ;

loopStatement
    : LOOP statementSequence END
    ;

forStatement
    : FOR ident ':=' expr TO expr (BY expr)? DO statementSequence END
    ;

withStatement
    : WITH bindingList DO statementSequence END
    ;

bindingList
    : binding (',' binding)*
    ;

binding
    : ident '=' expr
    ;

typecaseStatement
    : TYPECASE expr OF '|'? typecaseArm ('|' typecaseArm)* (ELSE statementSequence)? END
    ;

typecaseArm
    : typeList ('(' ident ')')? '=>' statementSequence
    ;

tryStatement
    : TRY statementSequence (exceptClause | finallyClause)
    ;

exceptClause
    : EXCEPT '|'? handler ('|' handler)* (ELSE statementSequence)? END
    ;

handler
    : handlerLabelList ('(' ident ')')? '=>' statementSequence
    ;

handlerLabelList
    : qualident (',' qualident)*
    ;

finallyClause
    : FINALLY statementSequence END
    ;

lockStatement
    : LOCK expr DO statementSequence END
    ;

// ==========================================================================
// Expressions
// ==========================================================================

expr
    : simpleExpr (relOp simpleExpr)?
    ;

relOp
    : '=' | '#' | '<' | '<=' | '>' | '>=' | IN
    ;

simpleExpr
    : ('+' | '-')? term (addOp term)*
    ;

addOp
    : '+' | '-' | OR | '&'
    ;

term
    : factor (mulOp factor)*
    ;

mulOp
    : '*' | '/' | DIV | MOD | AND
    ;

factor
    : NOT factor
    | '(' expr ')'
    | aggregateConstructor
    | designator
    | literal
    ;

// Named aggregateConstructor, not constructor: a parser rule named
// `constructor` generates a TypeScript method/class member literally called
// `constructor`, which collides with the reserved JS/TS class-constructor
// method name and fails to compile under the Antlr4ng (TypeScript) target.
aggregateConstructor
    : type_ '{' (constructorElement (',' constructorElement)*)? '}'
    ;

constructorElement
    : ident ':=' expr
    | expr ('..' expr)?
    ;

designator
    : ident designatorOp*
    ;

designatorOp
    : '.' ident
    | '[' exprList ']'
    | '^'
    | actualParameters
    ;

actualParameters
    : '(' (actualArg (',' actualArg)*)? ')'
    ;

actualArg
    : (ident ':=')? expr
    ;

exprList
    : expr (',' expr)*
    ;

literal
    : INTEGER
    | REAL
    | CHARLIT
    | STRING
    | NIL
    | TRUE
    | FALSE
    ;

qualident
    : ident ('.' ident)?
    ;

identList
    : ident (',' ident)*
    ;

ident
    : IDENT
    ;

// ==========================================================================
// Lexer
// ==========================================================================

AND         : 'AND';
ANY         : 'ANY';
ARRAY       : 'ARRAY';
AS          : 'AS';
BEGIN       : 'BEGIN';
BITS        : 'BITS';
BRANDED     : 'BRANDED';
BY          : 'BY';
CASE        : 'CASE';
CONST       : 'CONST';
DIV         : 'DIV';
DO          : 'DO';
ELSE        : 'ELSE';
ELSIF       : 'ELSIF';
END         : 'END';
EVAL        : 'EVAL';
EXCEPT      : 'EXCEPT';
EXCEPTION   : 'EXCEPTION';
EXIT        : 'EXIT';
EXPORTS     : 'EXPORTS';
FALSE       : 'FALSE';
FINALLY     : 'FINALLY';
FOR         : 'FOR';
FROM        : 'FROM';
GENERIC     : 'GENERIC';
IF          : 'IF';
IMPORT      : 'IMPORT';
IN          : 'IN';
INTERFACE   : 'INTERFACE';
LOCK        : 'LOCK';
LOOP        : 'LOOP';
METHODS     : 'METHODS';
MOD         : 'MOD';
MODULE      : 'MODULE';
NIL         : 'NIL';
NOT         : 'NOT';
OBJECT      : 'OBJECT';
OF          : 'OF';
OR          : 'OR';
OVERRIDES   : 'OVERRIDES';
PROCEDURE   : 'PROCEDURE';
RAISE       : 'RAISE';
RAISES      : 'RAISES';
READONLY    : 'READONLY';
RECORD      : 'RECORD';
REF         : 'REF';
REPEAT      : 'REPEAT';
RETURN      : 'RETURN';
REVEAL      : 'REVEAL';
ROOT        : 'ROOT';
SET         : 'SET';
THEN        : 'THEN';
TO          : 'TO';
TRUE        : 'TRUE';
TRY         : 'TRY';
TYPE        : 'TYPE';
TYPECASE    : 'TYPECASE';
UNSAFE      : 'UNSAFE';
UNTIL       : 'UNTIL';
UNTRACED    : 'UNTRACED';
VALUE       : 'VALUE';
VAR         : 'VAR';
WHILE       : 'WHILE';
WITH        : 'WITH';

IDENT
    : LETTER (LETTER | DIGIT | '_')*
    ;

INTEGER
    : DIGIT+ ('_' BASED_DIGIT+)?
    ;

REAL
    : DIGIT+ '.' DIGIT+ (('E' | 'D' | 'X') ('+' | '-')? DIGIT+)?
    ;

CHARLIT
    : '\'' (ESC | ~['\\]) '\''
    ;

STRING
    : '"' (ESC | ~["\\])* '"'
    ;

fragment ESC
    : '\\' .
    ;

fragment LETTER
    : [A-Za-z]
    ;

fragment DIGIT
    : [0-9]
    ;

fragment BASED_DIGIT
    : [0-9A-Za-z]
    ;

COMMENT
    : '(*' .*? '*)' -> skip
    ;

PRAGMA
    : '<*' .*? '*>' -> skip
    ;

WS
    : [ \t\r\n]+ -> skip
    ;
