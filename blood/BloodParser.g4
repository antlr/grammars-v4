/*
BSD License

Copyright (c) 2026, Tom Everett
All rights reserved.

Redistribution and use in source and binary forms, with or without
modification, are permitted provided that the following conditions are met:

1. Redistributions of source code must retain the above copyright notice, this
   list of conditions and the following disclaimer.
2. Redistributions in binary form must reproduce the above copyright notice,
   this list of conditions and the following disclaimer in the documentation
   and/or other materials provided with the distribution.

THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" AND
ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED
WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE
FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL
DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR
SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY,
OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
*/

// Parser grammar for the Blood programming language (https://blood-lang.org/).
// Covers the core item, statement, and expression forms documented at
// https://github.com/anomalyco/blood (skills/blood/references/language.md
// and editors/tree-sitter/grammar.js); it does not model string
// interpolation, the external-scanner line-start rules, or every
// compile-time attribute/derive form.
parser grammar BloodParser;

options {
    tokenVocab = BloodLexer;
}

sourceFile
    : item* EOF
    ;

item
    : attribute* visibility? itemKind
    ;

itemKind
    : fnItem
    | structItem
    | enumItem
    | traitItem
    | implItem
    | constItem
    | typeItem
    | testItem
    | serviceItem
    | layerItem
    | namespaceItem
    ;

visibility
    : PUB
    | PRIV
    ;

attribute
    : AT qualifiedName (LPAREN attributeArgList? RPAREN)?
    ;

attributeArgList
    : attributeArg (COMMA attributeArg)*
    ;

attributeArg
    : (IDENTIFIER COLON)? expression
    ;

qualifiedName
    : identifier (DOT identifier)*
    ;

identifier
    : IDENTIFIER
    | RAW_IDENTIFIER
    | SELFTYPE
    | SELF
    ;

genericParams
    : LT genericParam (COMMA genericParam)* GT
    ;

genericParam
    : identifier (COLON typeBound)?
    ;

typeBound
    : type_ (PLUS type_)*
    ;

fnItem
    : FN identifier genericParams? LPAREN paramList? RPAREN (ARROW type_)? fnClause* fnBody?
    ;

fnClause
    : needsClause
    | failsClause
    | whereClause
    | requiresClause
    | ensuresClause
    ;

needsClause
    : NEEDS LBRACE typeList? RBRACE
    ;

failsClause
    : FAILS (LBRACE typeList? RBRACE | type_)
    ;

whereClause
    : WHERE whereItem (COMMA whereItem)*
    ;

whereItem
    : identifier COLON typeBound
    | expression
    ;

requiresClause
    : REQUIRES expression
    ;

ensuresClause
    : ENSURES expression
    ;

fnBody
    : block
    | EQ expression SEMI?
    ;

paramList
    : param (COMMA param)*
    ;

param
    : DOTDOTDOT
    | SELF
    | attribute* paramBinder? identifier COLON type_ (EQ expression)?
    ;

paramBinder
    : MUT
    | MOVE
    | VIEW
    ;

structItem
    : STRUCT identifier genericParams? (LBRACE fieldList? RBRACE | SEMI)
    ;

fieldList
    : field (COMMA field)* COMMA?
    ;

field
    : attribute* identifier COLON type_ (EQ expression)?
    ;

enumItem
    : ENUM identifier genericParams? LBRACE enumVariant (COMMA enumVariant)* COMMA? RBRACE
    ;

enumVariant
    : attribute* identifier (LBRACE fieldList? RBRACE | LPAREN typeList? RPAREN)?
    ;

traitItem
    : TRAIT identifier genericParams? LBRACE traitMember* RBRACE
    ;

traitMember
    : fnItem
    | typeItem
    ;

implItem
    : IMPL genericParams? type_ (FOR type_)? LBRACE implMember* RBRACE
    ;

implMember
    : fnItem
    | constItem
    | typeItem
    ;

constItem
    : CONST identifier COLON type_ EQ expression SEMI?
    ;

typeItem
    : TYPE identifier genericParams? EQ type_ (WHERE expression)? SEMI?
    ;

testItem
    : TEST STRING_LIT (LPAREN paramList? RPAREN)? block
    ;

serviceItem
    : SERVICE identifier genericParams? LBRACE serviceMember* RBRACE
    ;

serviceMember
    : attribute* fnItem
    ;

layerItem
    : LAYER identifier genericParams? LBRACE layerMember* RBRACE
    ;

layerMember
    : fnItem
    | constItem
    ;

namespaceItem
    : NAMESPACE qualifiedName LBRACE item* RBRACE
    ;

typeList
    : type_ (COMMA type_)*
    ;

type_
    : VIEW type_
    | AMP type_
    | LBRACKET type_ (SEMI expression)? RBRACKET
    | LPAREN typeList? RPAREN
    | qualifiedName genericArgs?
    ;

genericArgs
    : LT typeList GT
    ;

block
    : LBRACE blockHeader? statement* RBRACE
    ;

blockHeader
    : closureParams FATARROW
    ;

closureParams
    : identifier (COMMA identifier)*
    ;

statement
    : letStatement
    | deferStatement
    | expressionStatement
    ;

letStatement
    : LET ASSERT? MUT? pattern (COLON type_)? EQ expression (ELSE block)? SEMI?
    ;

deferStatement
    : (DEFER | ERRDEFER) expression SEMI?
    ;

expressionStatement
    : expression SEMI?
    ;

expression
    : assignmentExpression
    ;

assignmentExpression
    : rangeExpression (assignOp assignmentExpression)?
    ;

assignOp
    : EQ
    | PLUSEQ
    | MINUSEQ
    | STAREQ
    | SLASHEQ
    | PERCENTEQ
    | ANDEQ
    | OREQ
    | CARETEQ
    | SHLEQ
    | SHREQ
    ;

rangeExpression
    : nullCoalesceExpression ((DOTDOT | DOTDOTEQ) nullCoalesceExpression?)?
    ;

nullCoalesceExpression
    : orExpression (QUESTIONQUESTION nullCoalesceExpression)?
    ;

orExpression
    : andExpression (OROR andExpression)*
    ;

andExpression
    : isExpression (ANDAND isExpression)*
    ;

isExpression
    : equalityExpression (IS pattern)?
    ;

equalityExpression
    : relationalExpression ((EQEQ | NEQ) relationalExpression)*
    ;

relationalExpression
    : bitOrExpression ((LT | LE | GT | GE) bitOrExpression)*
    ;

bitOrExpression
    : bitXorExpression (PIPE bitXorExpression)*
    ;

bitXorExpression
    : bitAndExpression (CARET bitAndExpression)*
    ;

bitAndExpression
    : shiftExpression (AMP shiftExpression)*
    ;

shiftExpression
    : additiveExpression ((SHL | SHR) additiveExpression)*
    ;

additiveExpression
    : multiplicativeExpression ((PLUS | MINUS) multiplicativeExpression)*
    ;

multiplicativeExpression
    : castExpression ((STAR | SLASH | PERCENT) castExpression)*
    ;

castExpression
    : unaryExpression (AS type_)*
    ;

unaryExpression
    : (BANG | MINUS | TILDE | MOVE) unaryExpression
    | catchExpression
    ;

catchExpression
    : postfixExpression (CATCH LBRACE matchArmList? RBRACE)?
    ;

postfixExpression
    : primaryExpression postfixOp*
    ;

postfixOp
    : DOT identifier (LPAREN argList? RPAREN)?
    | DOT INTEGER_LIT
    | genericArgs? LPAREN argList? RPAREN
    | LBRACKET indexArg RBRACKET
    | QUESTION
    | block
    ;

indexArg
    : expression? DOTDOT expression?
    | expression
    ;

argList
    : arg (COMMA arg)*
    ;

arg
    : (IDENTIFIER COLON)? (MUT | MOVE | DOTDOTDOT)? expression
    ;

primaryExpression
    : literal
    | DOT identifier (LPAREN argList? RPAREN)?
    | DOT LBRACE fieldInitList? RBRACE
    | qualifiedName genericArgs? LBRACE fieldInitList RBRACE
    | qualifiedName
    | DOLLAR identifier
    | DOLLAR LPAREN expression RPAREN
    | LPAREN expression (COMMA expression)* COMMA? RPAREN
    | LBRACKET listItems? RBRACKET
    | ifExpression
    | matchExpression
    | whileExpression
    | forExpression
    | loopExpression
    | tryExpression
    | tryBlockExpression
    | returnExpression
    | breakExpression
    | continueExpression
    | assertExpression
    | failExpression
    | quoteExpression
    | block
    ;

listItems
    : expression SEMI expression
    | expression (COMMA expression)* COMMA?
    ;

fieldInitList
    : fieldInit (COMMA fieldInit)* COMMA?
    ;

fieldInit
    : DOTDOT expression
    | identifier (COLON expression)?
    ;

ifExpression
    : IF expression block (ELSE (ifExpression | block))?
    ;

matchExpression
    : MATCH expression LBRACE matchArmList? RBRACE
    ;

matchArmList
    : matchArm (COMMA? matchArm)* COMMA?
    ;

matchArm
    : pattern (IF expression)? FATARROW expression
    ;

whileExpression
    : WHILE expression block
    ;

forExpression
    : FOR pattern IN (MUT | MOVE)? expression block (ELSE block)?
    ;

loopExpression
    : LOOP (LPAREN loopBinding (COMMA loopBinding)* RPAREN)? block
    ;

loopBinding
    : identifier (COLON type_)? EQ expression
    ;

tryExpression
    : TRY expression
    ;

tryBlockExpression
    : TRY block (CATCH LBRACE matchArmList? RBRACE)?
    ;

returnExpression
    : RETURN expression?
    ;

breakExpression
    : BREAK expression?
    ;

continueExpression
    : CONTINUE expression?
    ;

assertExpression
    : ASSERT expression
    ;

failExpression
    : FAIL expression?
    ;

quoteExpression
    : QUOTE block
    ;

literal
    : INTEGER_LIT
    | FLOAT_LIT
    | STRING_LIT
    | BLOCK_STRING_LIT
    | RAW_STRING_LIT
    | BYTES_STRING_LIT
    | CSTR_STRING_LIT
    | CHAR_LIT
    | TRUE
    | FALSE
    ;

pattern
    : orPattern
    ;

orPattern
    : primaryPattern (PIPE primaryPattern)*
    ;

primaryPattern
    : IDENTIFIER
    | literal
    | MINUS (INTEGER_LIT | FLOAT_LIT)
    | DOT identifier (LPAREN patternList? RPAREN | LBRACE patternFieldList? RBRACE)?
    | qualifiedName LBRACE patternFieldList? RBRACE
    | LPAREN patternList? RPAREN
    ;

patternList
    : pattern (COMMA pattern)*
    ;

patternFieldList
    : DOTDOT
    | patternField (COMMA patternField)* (COMMA DOTDOT)?
    ;

patternField
    : identifier (COLON pattern)?
    ;
