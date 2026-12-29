/*
MIT License

Copyright (c) 2026 Rahul Chaube

Permission is hereby granted, free of charge, to any person obtaining a copy
of this software and associated documentation files (the "Software"), to deal
in the Software without restriction, including without limitation the rights
to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
copies of the Software, and to permit persons to whom the Software is
furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in all
copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
SOFTWARE.
*/

// $antlr-format alignTrailingComments true, columnLimit 150, minEmptyLines 1, maxEmptyLinesToKeep 1, reflowComments false, useTab false
// $antlr-format allowShortRulesOnASingleLine false, allowShortBlocksOnASingleLine true, alignSemicolons hanging, alignColons hanging

grammar Blyx;

program
    : item* EOF
    ;

item
    : fnDef
    | structDef
    | enumDef
    | traitDef
    | implBlock
    | actorDef
    | taskDef
    | useDecl
    | modDecl
    | constDef
    | typeAlias
    ;

fnDef
    : KW_PUB? KW_ASYNC? KW_FN IDENT genericParams? LPAREN paramList? RPAREN (ARROW typeSpec)? block
    ;

genericParams
    : LT genericParam (COMMA genericParam)* COMMA? GT
    ;

genericParam
    : IDENT (COLON IDENT)?
    ;

paramList
    : param (COMMA param)* COMMA?
    ;

param
    : IDENT COLON typeSpec
    ;

typeSpec
    : KW_SELF
    | IDENT
    ;

structDef
    : KW_PUB? KW_STRUCT IDENT (LBRACE paramList? RBRACE)?
    ;

enumDef
    : KW_PUB? KW_ENUM IDENT (LBRACE identList? RBRACE)?
    ;

identList
    : IDENT (COMMA IDENT)* COMMA?
    ;

traitDef
    : KW_PUB? KW_TRAIT IDENT (LBRACE fnDef* RBRACE)?
    ;

implBlock
    : KW_IMPL IDENT (KW_FOR IDENT)? (LBRACE fnDef* RBRACE)?
    ;

actorDef
    : KW_PUB? KW_ACTOR IDENT (LBRACE paramList? RBRACE)?
    ;

taskDef
    : KW_PUB? KW_TASK IDENT LPAREN paramList? RPAREN (ARROW typeSpec)? block
    ;

useDecl
    : KW_PUB? KW_USE IDENT (COLON_COLON IDENT)* SEMI?
    ;

modDecl
    : KW_PUB? KW_MOD IDENT SEMI?
    ;

constDef
    : KW_PUB? KW_CONST IDENT COLON typeSpec EQ expression SEMI?
    ;

typeAlias
    : KW_PUB? KW_TYPE IDENT EQ typeSpec SEMI?
    ;

block
    : LBRACE statement* expression? RBRACE
    ;

statement
    : letStmt
    | returnStmt
    | breakStmt
    | continueStmt
    | blockExpr SEMI?
    | expression SEMI
    ;

letStmt
    : KW_LET KW_MUT? IDENT (COLON typeSpec)? (EQ expression)? SEMI?
    ;

returnStmt
    : KW_RETURN expression? SEMI?
    ;

breakStmt
    : KW_BREAK expression? SEMI?
    ;

continueStmt
    : KW_CONTINUE SEMI?
    ;

expression
    : primaryExpr                                                        # PrimaryExpression
    | expression LPAREN argList? RPAREN                                  # CallExpression
    | expression DOT IDENT                                               # FieldAccessExpression
    | IDENT BANG LPAREN argList? RPAREN                                  # MacroCallExpression
    | (MINUS | BANG) expression                                          # UnaryExpression
    | expression (STAR | SLASH | PERCENT) expression                     # MultiplicativeExpression
    | expression (PLUS | MINUS) expression                               # AdditiveExpression
    | expression (SHL | SHR) expression                                  # ShiftExpression
    | expression AMP expression                                          # BitAndExpression
    | expression CARET expression                                        # BitXorExpression
    | expression PIPE expression                                         # BitOrExpression
    | expression (LT | GT | LE | GE) expression                          # RelationalExpression
    | expression (EQ_EQ | NE) expression                                 # EqualityExpression
    | expression AND_AND expression                                      # LogicalAndExpression
    | expression OR_OR expression                                        # LogicalOrExpression
    | <assoc = right> IDENT assignOp expression                          # AssignExpression
    ;

assignOp
    : EQ
    | PLUS_EQ
    | MINUS_EQ
    | STAR_EQ
    | SLASH_EQ
    | PERCENT_EQ
    | AMP_EQ
    | PIPE_EQ
    | CARET_EQ
    | SHL_EQ
    | SHR_EQ
    ;

primaryExpr
    : literal
    | IDENT
    | LPAREN RPAREN
    | LPAREN expression RPAREN
    | LPAREN expression COMMA (expression (COMMA expression)* COMMA?)? RPAREN
    | LBRACK argList? RBRACK
    | blockExpr
    | aiExpr
    | orchestrateExpr
    | closureExpr
    | structLiteral
    ;

structLiteral
    : IDENT LBRACE (structFieldInit (COMMA structFieldInit)* COMMA?)? RBRACE
    ;

structFieldInit
    : IDENT COLON expression
    ;

blockExpr
    : ifExpr
    | whileExpr
    | forExpr
    | loopExpr
    | matchExpr
    | block
    ;

ifExpr
    : KW_IF expression block (KW_ELSE (ifExpr | block))?
    ;

whileExpr
    : KW_WHILE expression block
    ;

forExpr
    : KW_FOR IDENT KW_IN expression (DOT_DOT | DOT_DOT_EQ) expression block
    ;

loopExpr
    : KW_LOOP block
    ;

matchExpr
    : KW_MATCH expression LBRACE (matchArm (COMMA matchArm)* COMMA?)? RBRACE
    ;

matchArm
    : pattern (KW_IF expression)? FAT_ARROW expression
    ;

pattern
    : MINUS INT_LITERAL
    | literal
    | IDENT
    | LPAREN (pattern (COMMA pattern)* COMMA?)? RPAREN
    ;

aiExpr
    : (KW_GENERATE | KW_REASON) LPAREN expression (COMMA expression)? RPAREN
    ;

orchestrateExpr
    : KW_ORCHESTRATE LPAREN argList? RPAREN
    ;

closureExpr
    : KW_ASYNC? (PIPE identList? PIPE | OR_OR) expression
    ;

argList
    : expression (COMMA expression)* COMMA?
    ;

literal
    : INT_LITERAL
    | FLOAT_LITERAL
    | STRING_LITERAL
    | CHAR_LITERAL
    | KW_TRUE
    | KW_FALSE
    | KW_NULL
    ;

// Keywords (45 reserved keywords in Blyx)

KW_ACTOR       : 'actor';
KW_AS          : 'as';
KW_ASYNC       : 'async';
KW_AWAIT       : 'await';
KW_BREAK       : 'break';
KW_CONST       : 'const';
KW_CONTINUE    : 'continue';
KW_DYN         : 'dyn';
KW_ELSE        : 'else';
KW_ENUM        : 'enum';
KW_EXTERN      : 'extern';
KW_FALSE       : 'false';
KW_FN          : 'fn';
KW_FOR         : 'for';
KW_GENERATE    : 'generate';
KW_GPU         : 'gpu';
KW_IF          : 'if';
KW_IMPL        : 'impl';
KW_IN          : 'in';
KW_LET         : 'let';
KW_LOOP        : 'loop';
KW_MATCH       : 'match';
KW_MOD         : 'mod';
KW_MOVE        : 'move';
KW_MUT         : 'mut';
KW_NULL        : 'null';
KW_ORCHESTRATE : 'orchestrate';
KW_PARALLEL    : 'parallel';
KW_PUB         : 'pub';
KW_REASON      : 'reason';
KW_REF         : 'ref';
KW_RETURN      : 'return';
KW_SELF        : 'self';
KW_SPAWN       : 'spawn';
KW_STRUCT      : 'struct';
KW_SUPER       : 'super';
KW_TASK        : 'task';
KW_TENSOR      : 'tensor';
KW_TRAIT       : 'trait';
KW_TRUE        : 'true';
KW_TYPE        : 'type';
KW_UNSAFE      : 'unsafe';
KW_USE         : 'use';
KW_WHERE       : 'where';
KW_WHILE       : 'while';

// Literals

FLOAT_LITERAL
    : DEC_DIGITS '.' DEC_DIGITS FLOAT_EXPONENT? FLOAT_SUFFIX?
    | DEC_DIGITS FLOAT_EXPONENT FLOAT_SUFFIX?
    | DEC_DIGITS FLOAT_SUFFIX
    ;

INT_LITERAL
    : ('0' [xX] HEX_DIGIT (HEX_DIGIT | '_')* | '0' [oO] [0-7] [0-7_]* | '0' [bB] [01] [01_]* | DEC_DIGITS) INT_SUFFIX?
    ;

STRING_LITERAL
    : '"' (ESCAPE_SEQUENCE | ~["\\])* '"'
    ;

CHAR_LITERAL
    : '\'' (ESCAPE_SEQUENCE | ~['\\\r\n]) '\''
    ;

// Operators and punctuation

SHL_EQ      : '<<=';
SHR_EQ      : '>>=';
DOT_DOT_DOT : '...';
DOT_DOT_EQ  : '..=';
DOT_DOT     : '..';
COLON_COLON : '::';
ARROW       : '->';
FAT_ARROW   : '=>';
EQ_EQ       : '==';
NE          : '!=';
LE          : '<=';
GE          : '>=';
AND_AND     : '&&';
OR_OR       : '||';
SHL         : '<<';
SHR         : '>>';
PLUS_EQ     : '+=';
MINUS_EQ    : '-=';
STAR_EQ     : '*=';
SLASH_EQ    : '/=';
PERCENT_EQ  : '%=';
AMP_EQ      : '&=';
PIPE_EQ     : '|=';
CARET_EQ    : '^=';

PLUS     : '+';
MINUS    : '-';
STAR     : '*';
SLASH    : '/';
PERCENT  : '%';
EQ       : '=';
BANG     : '!';
LT       : '<';
GT       : '>';
AMP      : '&';
PIPE     : '|';
CARET    : '^';
TILDE    : '~';
AT       : '@';
HASH     : '#';
QUESTION : '?';
DOLLAR   : '$';

LBRACE : '{';
RBRACE : '}';
LPAREN : '(';
RPAREN : ')';
LBRACK : '[';
RBRACK : ']';
COMMA  : ',';
SEMI   : ';';
COLON  : ':';
DOT    : '.';

// Identifiers

IDENT
    : [\p{L}_] [\p{L}\p{Nd}_]*
    ;

// Comments, shebang, and whitespace

SHEBANG
    : '#!' (~'[' ~[\r\n]*)? -> channel(HIDDEN)
    ;

DOC_COMMENT
    : '//' [/!] ~[\r\n]* -> channel(HIDDEN)
    ;

LINE_COMMENT
    : '//' ~[\r\n]* -> channel(HIDDEN)
    ;

BLOCK_COMMENT
    : '/*' (BLOCK_COMMENT | .)*? '*/' -> channel(HIDDEN)
    ;

WS
    : [ \t\r\n\u000C]+ -> channel(HIDDEN)
    ;

// Fragments

fragment DEC_DIGITS
    : [0-9] [0-9_]*
    ;

fragment HEX_DIGIT
    : [0-9a-fA-F]
    ;

fragment FLOAT_EXPONENT
    : [eE] [+-]? [0-9] [0-9_]*
    ;

fragment FLOAT_SUFFIX
    : 'f16'
    | 'f32'
    | 'f64'
    ;

fragment INT_SUFFIX
    : 'i8'
    | 'i16'
    | 'i32'
    | 'i64'
    | 'i128'
    | 'isize'
    | 'u8'
    | 'u16'
    | 'u32'
    | 'u64'
    | 'u128'
    | 'usize'
    ;

fragment ESCAPE_SEQUENCE
    : '\\' (['"\\nrt0] | 'u{' HEX_DIGIT HEX_DIGIT? HEX_DIGIT? HEX_DIGIT? HEX_DIGIT? HEX_DIGIT? '}' | .)
    ;
