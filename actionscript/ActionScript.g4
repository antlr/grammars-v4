/*
 * ActionScript 3.0 grammar for ANTLR4.
 *
 * ActionScript 3.0 is an ECMAScript-derived, class-based, strongly (optionally)
 * typed scripting language created by Macromedia/Adobe for the Flash Player and
 * AIR runtimes. This grammar targets the syntax described in the "ActionScript
 * 3.0 Language and Components Reference" and the (informal) "ActionScript 3.0
 * Overview" published by Adobe -- see README.md for links.
 *
 * Scope: package/class/interface declarations, typed variable and function
 * declarations, inheritance (extends/implements), namespace/access modifiers
 * (public/private/protected/internal/static/final/override/dynamic/native),
 * the standard statement forms (if/for/for each/while/do-while/switch/
 * try-catch-finally/return/throw/break/continue), and expressions including
 * the AS3-specific `is`/`as` operators. E4X (XML literals) and some of the
 * more exotic metadata/namespace forms are intentionally out of scope -- see
 * README.md "Notes".
 */

grammar ActionScript;

// ---------------------------------------------------------------------
// Parser rules
// ---------------------------------------------------------------------

compilationUnit
    : packageDeclaration* directive* EOF
    ;

packageDeclaration
    : 'package' qualifiedName? '{' directive* '}'
    ;

directive
    : importStatement
    | metadataAnnotation
    | classDeclaration
    | interfaceDeclaration
    | functionDeclaration
    | variableDeclaration ';'
    | statement
    ;

importStatement
    : 'import' qualifiedName ('.' '*')? ';'
    ;

metadataAnnotation
    : '[' Identifier ('(' metadataArgumentList? ')')? ']'
    ;

metadataArgumentList
    : metadataArgument (',' metadataArgument)*
    ;

metadataArgument
    : (Identifier '=')? (StringLiteral | NumericLiteral | Identifier)
    ;

qualifiedName
    : Identifier ('.' Identifier)*
    ;

typeName
    : qualifiedName ('.' '<' typeName '>')?
    | '*'
    ;

typeNameList
    : typeName (',' typeName)*
    ;

modifier
    : 'public'
    | 'private'
    | 'protected'
    | 'internal'
    | 'static'
    | 'final'
    | 'override'
    | 'dynamic'
    | 'native'
    ;

classDeclaration
    : metadataAnnotation* modifier* 'class' Identifier
      ('extends' typeName)? ('implements' typeNameList)? classBody
    ;

classBody
    : '{' classMember* '}'
    ;

classMember
    : metadataAnnotation* modifier* variableDeclaration ';'
    | metadataAnnotation* modifier* functionDeclaration
    | staticInitializer
    ;

staticInitializer
    : 'static' block
    ;

interfaceDeclaration
    : metadataAnnotation* modifier* 'interface' Identifier
      ('extends' typeNameList)? interfaceBody
    ;

interfaceBody
    : '{' interfaceMember* '}'
    ;

interfaceMember
    : functionSignature ';'
    ;

functionDeclaration
    : 'function' accessor? Identifier '(' parameterList? ')' (':' typeAnnotation)? (block | ';')
    ;

functionSignature
    : 'function' accessor? Identifier '(' parameterList? ')' (':' typeAnnotation)?
    ;

accessor
    : 'get'
    | 'set'
    ;

parameterList
    : parameter (',' parameter)*
    ;

parameter
    : '...' Identifier
    | Identifier (':' typeAnnotation)? ('=' expression)?
    ;

typeAnnotation
    : '*'
    | 'void'
    | typeName
    ;

variableDeclaration
    : ('var' | 'const') variableDeclarator (',' variableDeclarator)*
    ;

variableDeclarator
    : Identifier (':' typeAnnotation)? ('=' expression)?
    ;

block
    : '{' statement* '}'
    ;

statement
    : block
    | variableDeclaration ';'
    | ifStatement
    | forStatement
    | forEachStatement
    | whileStatement
    | doWhileStatement
    | switchStatement
    | tryStatement
    | returnStatement
    | throwStatement
    | breakStatement
    | continueStatement
    | functionDeclaration
    | emptyStmt
    | labeledStatement
    | expressionStatement
    ;

labeledStatement
    : Identifier ':' statement
    ;

ifStatement
    : 'if' '(' expression ')' statement ('else' statement)?
    ;

forStatement
    : 'for' '(' forInit? ';' expression? ';' expressionList? ')' statement
    ;

forInit
    : variableDeclaration
    | expressionList
    ;

forEachStatement
    : 'for' 'each'? '(' forEachVar 'in' expression ')' statement
    ;

forEachVar
    : ('var' | 'const')? Identifier (':' typeAnnotation)?
    ;

whileStatement
    : 'while' '(' expression ')' statement
    ;

doWhileStatement
    : 'do' statement 'while' '(' expression ')' ';'
    ;

switchStatement
    : 'switch' '(' expression ')' '{' switchCase* '}'
    ;

switchCase
    : 'case' expression ':' statement*
    | 'default' ':' statement*
    ;

tryStatement
    : 'try' block catchClause* finallyClause?
    ;

catchClause
    : 'catch' '(' Identifier (':' typeAnnotation)? ')' block
    ;

finallyClause
    : 'finally' block
    ;

returnStatement
    : 'return' expression? ';'
    ;

throwStatement
    : 'throw' expression ';'
    ;

breakStatement
    : 'break' Identifier? ';'
    ;

continueStatement
    : 'continue' Identifier? ';'
    ;

emptyStmt
    : ';'
    ;

expressionStatement
    : expressionList ';'
    ;

expressionList
    : expression (',' expression)*
    ;

argumentList
    : expression (',' expression)*
    ;

arrayLiteral
    : '[' (expression (',' expression)*)? ']'
    ;

objectLiteral
    : '{' (objectProperty (',' objectProperty)*)? '}'
    ;

objectProperty
    : (Identifier | StringLiteral | NumericLiteral) ':' expression
    ;

functionExpression
    : 'function' Identifier? '(' parameterList? ')' (':' typeAnnotation)? block
    ;

primaryExpression
    : 'this'
    | 'super'
    | 'null'
    | 'undefined'
    | 'true'
    | 'false'
    | NumericLiteral
    | StringLiteral
    | RegexLiteral
    | Identifier
    | arrayLiteral
    | objectLiteral
    | functionExpression
    | '(' expression ')'
    ;

expression
    : primaryExpression                                                   # primaryExpr
    | 'new' typeName ('(' argumentList? ')')?                              # newExpr
    | expression '.' Identifier                                           # memberAccessExpr
    | expression '[' expression ']'                                       # indexExpr
    | expression '(' argumentList? ')'                                    # callExpr
    | expression ('++' | '--')                                            # postfixExpr
    | ('++' | '--' | '+' | '-' | '!' | '~' | 'typeof' | 'delete' | 'void') expression # unaryExpr
    | expression 'as' typeName                                            # asExpr
    | expression 'is' typeName                                            # isExpr
    | expression ('*' | '/' | '%') expression                             # mulExpr
    | expression ('+' | '-') expression                                   # addExpr
    | expression ('<<' | '>>>' | '>>') expression                         # shiftExpr
    | expression ('<=' | '>=' | '<' | '>' | 'instanceof' | 'in') expression # relExpr
    | expression ('===' | '!==' | '==' | '!=') expression                 # eqExpr
    | expression '&' expression                                          # bitAndExpr
    | expression '^' expression                                          # bitXorExpr
    | expression '|' expression                                          # bitOrExpr
    | expression '&&' expression                                         # logAndExpr
    | expression '||' expression                                         # logOrExpr
    | expression '?' expression ':' expression                           # condExpr
    | <assoc=right> expression assignOp expression                       # assignExpr
    ;

assignOp
    : '='
    | '+='
    | '-='
    | '*='
    | '/='
    | '%='
    | '<<='
    | '>>='
    | '>>>='
    | '&='
    | '^='
    | '|='
    ;

// ---------------------------------------------------------------------
// Lexer rules
// ---------------------------------------------------------------------

Package: 'package';
Import: 'import';
Class: 'class';
Interface: 'interface';
Extends: 'extends';
Implements: 'implements';
// Named FunctionKw, not Function: a lexer token named `Function` collides
// with Dart's built-in `Function` type. ANTLR's Dart target renames the
// generated token *constant* to `TOKEN_Function_` to dodge that, but the
// rule-accessor method bodies it also generates still reference the
// un-renamed `TOKEN_Function`, which doesn't exist -- a codegen bug in
// ANTLR's own Dart templates. Avoid the whole inconsistency by not using
// the colliding name at all.
FunctionKw: 'function';
Var: 'var';
Const: 'const';
Public: 'public';
Private: 'private';
Protected: 'protected';
Internal: 'internal';
Static: 'static';
Final: 'final';
Override: 'override';
Dynamic: 'dynamic';
Native: 'native';
Get: 'get';
Set: 'set';
Return: 'return';
If: 'if';
Else: 'else';
For: 'for';
Each: 'each';
In: 'in';
While: 'while';
Do: 'do';
Switch: 'switch';
Case: 'case';
Default: 'default';
Break: 'break';
Continue: 'continue';
Try: 'try';
Catch: 'catch';
Finally: 'finally';
Throw: 'throw';
New: 'new';
This: 'this';
Super: 'super';
Null: 'null';
Undefined: 'undefined';
TrueLiteral: 'true';
FalseLiteral: 'false';
Typeof: 'typeof';
Delete: 'delete';
Void: 'void';
Instanceof: 'instanceof';
Is: 'is';
As: 'as';

LParen: '(';
RParen: ')';
LBrace: '{';
RBrace: '}';
LBracket: '[';
RBracket: ']';
Semi: ';';
Comma: ',';
Dot: '.';
Ellipsis: '...';
Colon: ':';
Question: '?';

Assign: '=';
PlusAssign: '+=';
MinusAssign: '-=';
MulAssign: '*=';
DivAssign: '/=';
ModAssign: '%=';
ShlAssign: '<<=';
ShrAssign: '>>=';
UShrAssign: '>>>=';
AndAssign: '&=';
XorAssign: '^=';
OrAssign: '|=';

Eq: '==';
NotEq: '!=';
StrictEq: '===';
StrictNotEq: '!==';
Le: '<=';
Ge: '>=';
Lt: '<';
Gt: '>';

PlusPlus: '++';
MinusMinus: '--';
Plus: '+';
Minus: '-';
Star: '*';
Div: '/';
Mod: '%';
Not: '!';
BitNot: '~';
Shl: '<<';
Shr: '>>';
UShr: '>>>';
BitAnd: '&';
BitOr: '|';
BitXor: '^';
And: '&&';
Or: '||';

Identifier: IdentifierStart IdentifierPart*;

NumericLiteral
    : DecimalLiteral
    | HexLiteral
    ;

StringLiteral
    : '"' DoubleStringChar* '"'
    | '\'' SingleStringChar* '\''
    ;

RegexLiteral
    : '/' RegexChar+ '/' [a-z]*
    ;

LineComment: '//' ~[\r\n]* -> channel(HIDDEN);
BlockComment: '/*' .*? '*/' -> channel(HIDDEN);
WhiteSpace: [ \t\r\n\u000C]+ -> channel(HIDDEN);

fragment DecimalLiteral
    : DecimalIntegerLiteral '.' [0-9]* ExponentPart?
    | '.' [0-9]+ ExponentPart?
    | DecimalIntegerLiteral ExponentPart?
    ;

fragment DecimalIntegerLiteral
    : '0'
    | [1-9] [0-9]*
    ;

fragment ExponentPart
    : [eE] [+-]? [0-9]+
    ;

fragment HexLiteral
    : '0' [xX] [0-9a-fA-F]+
    ;

fragment DoubleStringChar
    : ~["\\\r\n]
    | '\\' .
    ;

fragment SingleStringChar
    : ~['\\\r\n]
    | '\\' .
    ;

fragment RegexChar
    : ~[/\\\r\n]
    | '\\' .
    ;

fragment IdentifierStart
    : [a-zA-Z_$]
    ;

fragment IdentifierPart
    : [a-zA-Z0-9_$]
    ;
