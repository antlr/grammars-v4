/*
Clarion parser grammar.

Targets the modern, structured Clarion 6+ dialect (Windows Clarion, as opposed
to the older DOS/line-terminated "Clarion for DOS"/CPT dialect): structures
such as PROGRAM/MAP/MODULE, IF/THEN/ELSE, LOOP, and CASE/OF/OROF are all
closed with an explicit END keyword rather than a trailing period.

See clarion/README.md for sources, scope and known limitations.
*/
parser grammar ClarionParser;

options { tokenVocab = ClarionLexer; }

program
    : programHeader topLevelItem* EOF
    ;

programHeader
    : PROGRAM
    | MEMBER LPAREN STRING_LIT RPAREN
    ;

topLevelItem
    : includeDirective
    | mapStructure
    | procedureDeclaration
    | codeSection
    | dataDeclaration
    ;

includeDirective
    : INCLUDE LPAREN STRING_LIT (COMMA STRING_LIT)* RPAREN (COMMA ONCE)?
    ;

mapStructure
    : MAP mapItem* END
    ;

mapItem
    : moduleStructure
    | procedurePrototype
    ;

moduleStructure
    : MODULE LPAREN STRING_LIT RPAREN mapItem* END
    ;

procedurePrototype
    : identifier (PROCEDURE | FUNCTION)? LPAREN paramTypeList? RPAREN (COMMA attrItem)*
    ;

paramTypeList
    : paramType (COMMA paramType)*
    ;

paramType
    : STAR? ID (LPAREN argList? RPAREN)?
    ;

procedureDeclaration
    : label? (PROCEDURE | FUNCTION) (LPAREN paramList? RPAREN)? attribute*
      dataDeclaration*
      codeSection?
      routineDeclaration*
    ;

routineDeclaration
    : label ROUTINE
      dataDeclaration*
      codeSection?
    ;

paramList
    : param (COMMA param)*
    ;

param
    : STAR? ID (LPAREN argList? RPAREN)? (ID)?
    ;

// --- Data declarations ---
// A data declaration is a (optionally labelled) type with a comma-separated
// attribute list, optionally followed by a nested structure body (used for
// WINDOW/GROUP/QUEUE/RECORD/FILE/KEY structures, which contain further data
// declarations for their fields/controls and are closed with END).

dataDeclaration
    : label? dataType attribute* structureBody?
    ;

label
    : identifier
    | FIELD_ID
    ;

dataType
    : ID (LPAREN argList? RPAREN)?
    ;

attribute
    : COMMA attrItem
    ;

attrItem
    : ID (LPAREN argList? RPAREN)?
    ;

structureBody
    : dataDeclaration* END
    ;

identifier
    : ID
    | LABEL_ID
    ;

// --- CODE section & statements ---

codeSection
    : CODE statement*
    ;

statement
    : ifStatement
    | loopStatement
    | caseStatement
    | acceptStatement
    | doStatement
    | returnStatement
    | breakStatement
    | cycleStatement
    | assignmentStatement
    | callStatement
    ;

acceptStatement
    : ACCEPT statement* END
    ;

ifStatement
    : IF expr THEN? statement* elsifClause* elseClause? END   # ifBlock
    | IF expr THEN statement DOT                              # ifOneLine
    ;

elsifClause
    : ELSIF expr THEN? statement*
    ;

elseClause
    : ELSE statement*
    ;

loopStatement
    : LOOP loopControl? statement* END
    ;

loopControl
    : lvalue EQ expr TO expr (BY expr)?
    | WHILE expr
    | UNTIL expr
    ;

caseStatement
    : CASE expr ofClause+ elseClause? END
    ;

ofClause
    : OF expr (OROF expr)* statement*
    ;

doStatement
    : DO identifier
    ;

returnStatement
    : RETURN expr?
    ;

breakStatement
    : BREAK
    ;

cycleStatement
    : CYCLE
    ;

assignmentStatement
    : lvalue (ASSIGN | EQ | DEEP_ASSIGN) expr
    ;

callStatement
    : postfixExpr
    ;

lvalue
    : postfixExpr
    ;

// --- Expressions ---

expr
    : orExpr
    ;

orExpr
    : andExpr (OR andExpr)*
    ;

andExpr
    : notExpr (AND notExpr)*
    ;

notExpr
    : NOT notExpr
    | relExpr
    ;

relExpr
    : addExpr ((EQ | NE | LT | GT | LE | GE) addExpr)?
    ;

addExpr
    : mulExpr ((PLUS | MINUS | AMP) mulExpr)*
    ;

mulExpr
    : powExpr ((STAR | SLASH | PERCENT) powExpr)*
    ;

powExpr
    : unaryExpr (POWER unaryExpr)*
    ;

unaryExpr
    : (PLUS | MINUS) unaryExpr
    | postfixExpr
    ;

postfixExpr
    : primary (indexSuffix | dotSuffix)*
    ;

indexSuffix
    : LBRACK expr (COMMA expr)* RBRACK
    ;

dotSuffix
    : DOT ID (LPAREN argList? RPAREN)?
    ;

primary
    : ID (LPAREN argList? RPAREN)?
    | LABEL_ID
    | FIELD_ID
    | NUMBER
    | STRING_LIT
    | PICTURE_LIT
    | TRUE_
    | FALSE_
    | LPAREN expr RPAREN
    ;

argList
    : argItem (COMMA argItem)*
    ;

argItem
    : expr?
    ;
