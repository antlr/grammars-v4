/*
BSD License

Euphoria grammar for ANTLR4. See EuphoriaLexer.g4 and README.md for scope
notes; this covers the classic Euphoria 3.x (and compatible 2.x) dialect.
*/

parser grammar EuphoriaParser;

options {
    tokenVocab = EuphoriaLexer;
}

program
    : topLevelItem* EOF
    ;

topLevelItem
    : includeStatement
    | procedureDef
    | functionDef
    | statement
    ;

includeStatement
    : INCLUDE includePath
    ;

includePath
    : pathPart (DIV pathPart)*
    ;

pathPart
    : IDENTIFIER (DOT IDENTIFIER)*
    ;

procedureDef
    : (GLOBAL | LOCAL)? PROCEDURE IDENTIFIER LPAREN paramList? RPAREN
      statementList
      END PROCEDURE
    ;

functionDef
    : (GLOBAL | LOCAL)? FUNCTION IDENTIFIER LPAREN paramList? RPAREN
      statementList
      END FUNCTION
    ;

paramList
    : param (COMMA param)*
    ;

param
    : typeName IDENTIFIER
    ;

statementList
    : statement*
    ;

statement
    : declaration
    | constantDecl
    | assignmentStatement
    | callStatement
    | ifStatement
    | whileStatement
    | forStatement
    | returnStatement
    | exitStatement
    ;

declaration
    : (GLOBAL | LOCAL)? typeName identDeclList
    ;

constantDecl
    : (GLOBAL | LOCAL)? CONSTANT identDeclList
    ;

typeName
    : SEQUENCE
    | INTEGER
    | ATOM
    | OBJECT
    ;

identDeclList
    : identDecl (COMMA identDecl)*
    ;

identDecl
    : IDENTIFIER (ASSIGN expr)?
    ;

assignmentStatement
    : lvalue ASSIGN expr
    ;

lvalue
    : IDENTIFIER subscript*
    ;

subscript
    : LBRACK expr (DOTDOT expr)? RBRACK
    ;

callStatement
    : IDENTIFIER LPAREN argList? RPAREN
    ;

argList
    : expr (COMMA expr)*
    ;

ifStatement
    : IF expr THEN statementList
      (ELSIF expr THEN statementList)*
      (ELSE statementList)?
      END IF
    ;

whileStatement
    : WHILE expr DO statementList END WHILE
    ;

forStatement
    : FOR IDENTIFIER ASSIGN expr TO expr (BY expr)? DO statementList END FOR
    ;

returnStatement
    : RETURN expr?
    ;

exitStatement
    : EXIT
    ;

expr
    : LPAREN expr RPAREN                   # parenExpr
    | NOT expr                             # notExpr
    | MINUS expr                           # unaryMinusExpr
    | expr op = (MUL | DIV) expr           # mulDivExpr
    | expr op = (PLUS | MINUS) expr        # addSubExpr
    | expr CONCAT expr                     # concatExpr
    | expr op = (LT | GT | LE | GE | ASSIGN | NE) expr  # compareExpr
    | expr AND expr                        # andExpr
    | expr OR expr                         # orExpr
    | expr XOR expr                        # xorExpr
    | sequenceLiteral                      # seqLitExpr
    | functionCall                         # funcCallExpr
    | lvalue                               # lvalueExpr
    | literal                              # literalExpr
    ;

sequenceLiteral
    : LBRACE (expr (COMMA expr)*)? RBRACE
    ;

functionCall
    : IDENTIFIER LPAREN argList? RPAREN
    ;

literal
    : INT
    | FLOAT
    | HEXNUM
    | STRING
    | CHARLIT
    ;
