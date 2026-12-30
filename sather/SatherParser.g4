/*
BSD License

Parser grammar for Sather. See SatherLexer.g4 for background.

A Sather source file is a sequence of class definitions. A class
declaration may be "abstract" and/or a "value" class, may be
parameterized (e.g. "class LIST{T} is ... end;"), and may declare
multiple supertypes after "<" (e.g. "class FOO < $COMPARABLE, BAR is
... end;"), in addition to per-feature "include" clauses inside the
class body, which is Sather's more common multiple-inheritance idiom.

Entry rule: program
*/

parser grammar SatherParser;

options {
    tokenVocab = SatherLexer;
}

program
    : classDecl+ EOF
    ;

classDecl
    : ABSTRACT? PARTIAL? (VALUE)? CLASS IDENTIFIER typeParams?
      (LT typeSpec (COMMA typeSpec)*)?
      IS classFeature*
      END SEMI?
    ;

typeParams
    : LBRACE typeParam (COMMA typeParam)* RBRACE
    ;

typeParam
    : IDENTIFIER (LT typeSpec)?
    ;

typeSpec
    : DOLLAR? IDENTIFIER typeParamsActual?
    | ITER LBRACE typeSpec RBRACE
    | SAME
    ;

typeParamsActual
    : LBRACE typeSpec (COMMA typeSpec)* RBRACE
    ;

classFeature
    : includeDecl
    | attrDecl
    | constDecl
    | sharedDecl
    | routineDecl
    ;

includeDecl
    : INCLUDE typeSpec (COMMA typeSpec)* SEMI
    ;

attrDecl
    : PRIVATE? ATTR identList COLON typeSpec (ASSIGN expr)? SEMI
    ;

constDecl
    : PRIVATE? CONST identList COLON typeSpec (ASSIGN expr)? SEMI
    ;

sharedDecl
    : PRIVATE? SHARED identList COLON typeSpec (ASSIGN expr)? SEMI
    ;

identList
    : IDENTIFIER (COMMA IDENTIFIER)*
    ;

routineDecl
    : PRIVATE? IDENTIFIER paramList? (COLON typeSpec)?
      preSpec? postSpec?
      routineBody
      SEMI
    ;

// A routine with no "is ... end" body is an abstract (deferred)
// feature signature -- just the header terminated by ";".
routineBody
    : IS stmt* END
    |
    ;

paramList
    : LPAREN (param (COMMA param)*)? RPAREN
    ;

param
    : IDENTIFIER COLON typeSpec
    ;

preSpec
    : PRE expr
    ;

postSpec
    : POST expr
    ;

stmt
    : varDeclStmt
    | assignStmt
    | ifStmt
    | loopStmt
    | returnStmt
    | yieldStmt
    | exprStmt
    ;

// A local variable declaration, e.g. "res: COUNTER;" or
// "i, j: INT := 0;". Sather declares locals this way at the point of
// first use inside a routine body, rather than in a separate section.
varDeclStmt
    : identList COLON typeSpec (ASSIGN expr)? SEMI
    ;

assignStmt
    : lvalue ASSIGN expr SEMI
    ;

lvalue
    : (IDENTIFIER | SELF) (DOT IDENTIFIER)* (LBRACK expr RBRACK)?
    ;

ifStmt
    : IF expr THEN stmt*
      (ELSIF expr THEN stmt*)*
      (ELSE stmt*)?
      END SEMI
    ;

loopStmt
    : LOOP stmt* END SEMI
    ;

returnStmt
    : RETURN expr? SEMI
    ;

yieldStmt
    : YIELD expr? SEMI
    ;

exprStmt
    : expr SEMI
    ;

expr
    : expr DOT IDENTIFIER args?                      # callExpr
    | expr LBRACK expr RBRACK                          # indexExpr
    | NEW typeSpec?                                    # newInstanceExpr
    | MINUS expr                                      # unaryMinusExpr
    | NOT expr                                        # notExpr
    | expr (STAR | SLASH) expr                        # mulExpr
    | expr (PLUS | MINUS) expr                        # addExpr
    | expr (LT | GT | LE | GE | EQ | NE) expr          # relExpr
    | expr AND expr                                   # andExpr
    | expr OR expr                                    # orExpr
    | LPAREN expr RPAREN                               # parenExpr
    | SELF                                            # selfExpr
    | VOID                                            # voidExpr
    | TRUE_                                           # trueExpr
    | FALSE_                                          # falseExpr
    | INT_LIT                                         # intLitExpr
    | FLOAT_LIT                                       # floatLitExpr
    | CHAR_LIT                                        # charLitExpr
    | STRING_LIT                                      # stringLitExpr
    | IDENTIFIER args?                                 # idExpr
    ;

args
    : LPAREN (expr (COMMA expr)*)? RPAREN
    ;
