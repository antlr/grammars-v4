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

// A grammar for Object Pascal / Delphi, covering Borland's 1995-era Delphi
// language extensions (classes, interfaces, properties, exception handling,
// units) on top of the 1986 Turbo/Object Pascal object model, plus some
// later generics syntax. See README.md for scope notes relative to the
// repository's separate ISO-7185 `pascal` grammar.

grammar delphi;

options {
    caseInsensitive = true;
}

// ---------- top level ----------

goal
    : unit_ EOF
    | program_ EOF
    | library_ EOF
    | package_ EOF
    ;

program_
    : (PROGRAM identifier (LPAREN identifierList RPAREN)? SEMI)? usesClause? declSection* compoundStatement DOT
    ;

unit_
    : UNIT identifier SEMI interfaceSection implementationSection unitBody DOT
    ;

unitBody
    : INITIALIZATION statementList (FINALIZATION statementList)? END
    | compoundStatement
    | END
    ;

library_
    : LIBRARY identifier SEMI usesClause? declSection* compoundStatement DOT
    ;

package_
    : PACKAGE identifier SEMI (REQUIRES identifierList SEMI)? (CONTAINS identifierList SEMI)? END DOT
    ;

interfaceSection
    : INTERFACE usesClause? interfaceDeclItem*
    ;

interfaceDeclItem
    : constSection
    | typeSection
    | varSection
    | exportedHeading
    ;

exportedHeading
    : (procedureHeading | functionHeading) SEMI directivePart
    ;

implementationSection
    : IMPLEMENTATION usesClause? declSection*
    ;

usesClause
    : USES usesUnit (COMMA usesUnit)* SEMI
    ;

usesUnit
    : identifier (IN stringLiteral)?
    ;

// ---------- declarations ----------

declSection
    : labelSection
    | constSection
    | typeSection
    | varSection
    | procedureDecl
    | functionDecl
    | constructorDecl
    | destructorDecl
    ;

labelSection
    : LABEL label (COMMA label)* SEMI
    ;

label
    : identifier
    | unsignedInteger
    ;

constSection
    : CONST (constDecl)+
    ;

constDecl
    : identifier (COLON typeSpec)? EQUAL expression SEMI
    ;

typeSection
    : TYPE (typeDecl)+
    ;

typeDecl
    : identifier genericParams? EQUAL typeSpec SEMI
    | identifier EQUAL classRefType SEMI
    ;

classRefType
    : CLASS OF typeId
    ;

typeSpec
    : simpleType
    | stringType
    | structuredType
    | pointerType
    | procType
    | genericTypeId
    | typeId
    ;

simpleType
    : enumType
    | subrangeType
    ;

enumType
    : LPAREN identifierList RPAREN
    ;

subrangeType
    : expression DOTDOT expression
    ;

stringType
    : STRING (LBRACK expression RBRACK)?
    ;

structuredType
    : PACKED? structuredTypeKind
    ;

structuredTypeKind
    : arrayType
    | recordType
    | setType
    | fileType
    | classType
    | interfaceType
    ;

arrayType
    : ARRAY (LBRACK typeSpec (COMMA typeSpec)* RBRACK)? OF typeSpec
    ;

recordType
    : RECORD fieldList END
    ;

fieldList
    : (fieldDecl SEMI)* (variantSection SEMI?)?
    ;

fieldDecl
    : identifierList COLON typeSpec
    ;

variantSection
    : CASE identifier (COLON typeSpec)? OF variant (SEMI variant)*
    ;

variant
    : constList COLON LPAREN fieldList RPAREN
    ;

constList
    : constListElement (COMMA constListElement)*
    ;

constListElement
    : expression (DOTDOT expression)?
    ;

setType
    : SET OF typeSpec
    ;

fileType
    : FILE (OF typeSpec)?
    ;

pointerType
    : CARET typeId
    ;

procType
    : (PROCEDURE | FUNCTION) formalParameters? (COLON typeSpec)? (OF OBJECT)?
    ;

genericTypeId
    : typeId LT typeSpec (COMMA typeSpec)* GT
    ;

typeId
    : identifier (DOT identifier)*
    ;

// ---------- classes / interfaces ----------

classType
    : CLASS (ABSTRACT | SEALED)? classHeritage? classBody? END
    | CLASS
    ;

classHeritage
    : LPAREN identifier (COMMA identifier)* RPAREN
    ;

classBody
    : classMemberSection*
    ;

classMemberSection
    : visibility? classMember+
    ;

visibility
    : STRICT? (PRIVATE | PROTECTED | PUBLIC | PUBLISHED)
    ;

classMember
    : fieldSection
    | methodHeading
    | propertyDecl
    | constSection
    | typeSection
    | classVarSection
    ;

fieldSection
    : CLASS? VAR? identifierList COLON typeSpec SEMI
    ;

classVarSection
    : CLASS VAR identifierList COLON typeSpec SEMI
    ;

methodHeading
    : CLASS? (PROCEDURE | FUNCTION | CONSTRUCTOR | DESTRUCTOR) identifier genericParams? formalParameters? (COLON typeSpec)? SEMI
      directivePart
    ;

genericParams
    : LT identifier (COMMA identifier)* GT
    ;

directivePart
    : (methodDirective SEMI)*
    ;

methodDirective
    : VIRTUAL
    | DYNAMIC
    | OVERRIDE
    | OVERLOAD
    | ABSTRACT
    | REINTRODUCE
    | STATIC
    | INLINE
    | FINAL
    | (MESSAGE expression)
    | (CALLCONV_)
    ;

CALLCONV_
    : 'register'
    | 'pascal'
    | 'cdecl'
    | 'stdcall'
    | 'safecall'
    ;

propertyDecl
    : PROPERTY identifier (LBRACK formalParamList RBRACK)? (COLON typeSpec)? propertySpecifier* SEMI (DEFAULT SEMI)?
    ;

propertySpecifier
    : INDEX expression
    | READ identifier
    | WRITE identifier
    | STORED (identifier | boolLiteral)
    | (DEFAULT expression)
    | IMPLEMENTS identifier
    ;

interfaceType
    : INTERFACE (classHeritage)? (LBRACK stringLiteral RBRACK)? interfaceBody? END
    | INTERFACE
    ;

interfaceBody
    : (methodHeading | propertyDecl)*
    ;

// ---------- vars / routines ----------

varSection
    : (VAR | THREADVAR) (varDecl)+
    ;

varDecl
    : identifierList COLON typeSpec (EQUAL expression)? SEMI
    ;

procedureDecl
    : procedureHeading SEMI directivePart block SEMI
    ;

functionDecl
    : functionHeading SEMI directivePart block SEMI
    ;

constructorDecl
    : constructorHeading SEMI directivePart block SEMI
    ;

destructorDecl
    : destructorHeading SEMI directivePart block SEMI
    ;

procedureHeading
    : PROCEDURE qualifiedMethodName formalParameters?
    ;

functionHeading
    : FUNCTION qualifiedMethodName formalParameters? COLON typeSpec
    ;

constructorHeading
    : CONSTRUCTOR qualifiedMethodName formalParameters?
    ;

destructorHeading
    : DESTRUCTOR qualifiedMethodName formalParameters?
    ;

qualifiedMethodName
    : identifier genericParams? (DOT identifier)*
    ;

formalParameters
    : LPAREN (formalParamList)? RPAREN
    ;

formalParamList
    : formalParam (SEMI formalParam)*
    ;

formalParam
    : (VAR | CONST | OUT)? identifierList (COLON typeSpec)? (EQUAL expression)?
    ;

block
    : declSection* compoundStatement
    ;

// ---------- statements ----------

compoundStatement
    : BEGIN statementList END
    ;

statementList
    : (statement SEMI)* statement?
    ;

statement
    : labelledStatement
    | simpleStatement
    | structuredStatement
    |
    ;

labelledStatement
    : label COLON statement
    ;

simpleStatement
    : assignmentStatement
    | procedureCallStatement
    | gotoStatement
    | raiseStatement
    | inheritedStatement
    ;

assignmentStatement
    : designator (ASSIGN | PLUS_ASSIGN | MINUS_ASSIGN | STAR_ASSIGN | SLASH_ASSIGN) expression
    ;

procedureCallStatement
    : designator (actualParameters)?
    ;

inheritedStatement
    : INHERITED (designator actualParameters?)?
    ;

gotoStatement
    : GOTO label
    ;

raiseStatement
    : RAISE expression? (AT expression)?
    ;

structuredStatement
    : compoundStatement
    | conditionalStatement
    | repetitiveStatement
    | withStatement
    | tryStatement
    ;

conditionalStatement
    : ifStatement
    | caseStatement
    ;

ifStatement
    : IF expression THEN statement (ELSE statement)?
    ;

caseStatement
    : CASE expression OF caseListElement (SEMI caseListElement)* (SEMI? ELSE statementList SEMI?)? END
    ;

caseListElement
    : constList COLON statement
    ;

repetitiveStatement
    : whileStatement
    | repeatStatement
    | forStatement
    ;

whileStatement
    : WHILE expression DO statement
    ;

repeatStatement
    : REPEAT statementList UNTIL expression
    ;

forStatement
    : FOR identifier ASSIGN expression (TO | DOWNTO) expression DO statement
    | FOR identifier IN expression DO statement
    ;

withStatement
    : WITH designator (COMMA designator)* DO statement
    ;

tryStatement
    : TRY statementList (exceptBlock | finallyBlock) END
    ;

exceptBlock
    : EXCEPT (exceptionHandler+ (ELSE statementList)? | statementList)
    ;

exceptionHandler
    : ON (identifier COLON)? typeId DO statement SEMI?
    ;

finallyBlock
    : FINALLY statementList
    ;

// ---------- expressions ----------

expression
    : simpleExpression ((EQUAL | NOTEQUAL | LT | LE | GT | GE | IN | IS) simpleExpression)?
    ;

simpleExpression
    : sign? term ((PLUS | MINUS | OR | XOR) term)*
    ;

sign
    : PLUS
    | MINUS
    ;

term
    : factor ((STAR | SLASH | DIV | MOD | AND | SHL | SHR) factor)*
    ;

factor
    : AT_SIGN? designator actualParameters?
    | NOT factor
    | LPAREN expression RPAREN
    | setLiteral
    | unsignedConstant
    | INHERITED (identifier actualParameters?)?
    ;

setLiteral
    : LBRACK (constList)? RBRACK
    ;

unsignedConstant
    : unsignedNumber
    | stringLiteral
    | boolLiteral
    | NIL
    ;

boolLiteral
    : TRUE
    | FALSE
    ;

designator
    : identifier designatorItem*
    ;

designatorItem
    : DOT identifier
    | LBRACK expressionList RBRACK
    | CARET
    | actualParameters
    ;

actualParameters
    : LPAREN (expressionList)? RPAREN
    ;

expressionList
    : expression (COMMA expression)*
    ;

identifierList
    : identifier (COMMA identifier)*
    ;

identifier
    : IDENT
    | CALLCONV_
    | MESSAGE
    | READ
    | WRITE
    | INDEX
    | STORED
    | DEFAULT
    | IMPLEMENTS
    | VIRTUAL
    | DYNAMIC
    | OVERRIDE
    | OVERLOAD
    | ABSTRACT
    | SEALED
    | REINTRODUCE
    | STATIC
    | INLINE
    | FINAL
    | AT
    | ON
    | STRING
    | OBJECT
    ;

unsignedNumber
    : unsignedInteger
    | REAL_NUMBER
    ;

unsignedInteger
    : INTEGER_NUMBER
    | HEX_NUMBER
    | BIN_NUMBER
    ;

stringLiteral
    : STRING_LITERAL
    ;

// ====================== LEXER ======================

PROGRAM     : 'program';
UNIT        : 'unit';
LIBRARY     : 'library';
PACKAGE     : 'package';
USES        : 'uses';
INTERFACE   : 'interface';
IMPLEMENTATION : 'implementation';
INITIALIZATION : 'initialization';
FINALIZATION   : 'finalization';
REQUIRES    : 'requires';
CONTAINS    : 'contains';
CONST       : 'const';
TYPE        : 'type';
VAR         : 'var';
THREADVAR   : 'threadvar';
LABEL       : 'label';
PROCEDURE   : 'procedure';
FUNCTION    : 'function';
CONSTRUCTOR : 'constructor';
DESTRUCTOR  : 'destructor';
BEGIN       : 'begin';
END         : 'end';
ARRAY       : 'array';
RECORD      : 'record';
SET         : 'set';
FILE        : 'file';
OF          : 'of';
PACKED      : 'packed';
CLASS       : 'class';
OBJECT      : 'object';
STRICT      : 'strict';
PRIVATE     : 'private';
PROTECTED   : 'protected';
PUBLIC      : 'public';
PUBLISHED   : 'published';
PROPERTY    : 'property';
INDEX       : 'index';
READ        : 'read';
WRITE       : 'write';
STORED      : 'stored';
DEFAULT     : 'default';
IMPLEMENTS  : 'implements';
VIRTUAL     : 'virtual';
DYNAMIC     : 'dynamic';
OVERRIDE    : 'override';
OVERLOAD    : 'overload';
ABSTRACT    : 'abstract';
SEALED      : 'sealed';
REINTRODUCE : 'reintroduce';
STATIC      : 'static';
INLINE      : 'inline';
FINAL       : 'final';
MESSAGE     : 'message';
IF          : 'if';
THEN        : 'then';
ELSE        : 'else';
CASE        : 'case';
WHILE       : 'while';
DO          : 'do';
REPEAT      : 'repeat';
UNTIL       : 'until';
FOR         : 'for';
TO          : 'to';
DOWNTO      : 'downto';
WITH        : 'with';
TRY         : 'try';
EXCEPT      : 'except';
FINALLY     : 'finally';
ON          : 'on';
RAISE       : 'raise';
AT          : 'at';
GOTO        : 'goto';
INHERITED   : 'inherited';
NIL         : 'nil';
TRUE        : 'true';
FALSE       : 'false';
NOT         : 'not';
AND         : 'and';
OR          : 'or';
XOR         : 'xor';
SHL         : 'shl';
SHR         : 'shr';
DIV         : 'div';
MOD         : 'mod';
IN          : 'in';
IS          : 'is';
OUT         : 'out';
STRING      : 'string';

ASSIGN      : ':=';
PLUS_ASSIGN : '+=';
MINUS_ASSIGN: '-=';
STAR_ASSIGN : '*=';
SLASH_ASSIGN: '/=';
DOTDOT      : '..';
DOT         : '.';
COMMA       : ',';
SEMI        : ';';
COLON       : ':';
LPAREN      : '(';
RPAREN      : ')';
LBRACK      : '[' | '(.';
RBRACK      : ']' | '.)';
CARET       : '^';
AT_SIGN     : '@';
EQUAL       : '=';
NOTEQUAL    : '<>';
LE          : '<=';
GE          : '>=';
LT          : '<';
GT          : '>';
PLUS        : '+';
MINUS       : '-';
STAR        : '*';
SLASH       : '/';

IDENT
    : ('&')? [a-zA-Z_] [a-zA-Z_0-9]*
    ;

INTEGER_NUMBER
    : [0-9]+
    ;

REAL_NUMBER
    : [0-9]+ '.' [0-9]+ ([eE] [+-]? [0-9]+)?
    | [0-9]+ [eE] [+-]? [0-9]+
    ;

HEX_NUMBER
    : '$' [0-9a-fA-F]+
    ;

BIN_NUMBER
    : '%' [01]+
    ;

STRING_LITERAL
    : ('\'' ( '\'\'' | ~['] )* '\'' | '#' [0-9]+)+
    ;

WS
    : [ \t\r\n]+ -> skip
    ;

COMMENT_BRACE
    : '{' .*? '}' -> skip
    ;

COMMENT_PAREN
    : '(*' .*? '*)' -> skip
    ;

COMMENT_LINE
    : '//' ~[\r\n]* -> skip
    ;
