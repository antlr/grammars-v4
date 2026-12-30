/*
ZPL grammar for ANTLR4 -- parser rules.

See ZPLLexer.g4 for a short description of ZPL and zpl/README.md for the
reference manuals this grammar was written against.
*/
parser grammar ZPLParser;

options { tokenVocab = ZPLLexer; }

program
    : PROGRAM ID SEMI definition* EOF
    ;

definition
    : configVarDecl
    | varDecl
    | regionDecl
    | directionDecl
    | constantDecl
    | typeDecl
    | procedurePrototype
    | procedureDecl
    | externDecl
    ;

// ---- declarations ----

configVarDecl
    : CONFIG VAR configVarGroup+
    ;

configVarGroup
    : idList COLON typeSpec (EQ expr)? SEMI
    ;

varDecl
    : VAR varGroup+
    ;

varGroup
    : idList COLON typeSpec (EQ initializer)? SEMI
    ;

regionDecl
    : REGION regionGroup+
    ;

regionGroup
    : ID EQ regionLiteral SEMI
    ;

directionDecl
    : DIRECTION directionGroup+
    ;

directionGroup
    : ID EQ LBRACK signedIntList RBRACK SEMI
    ;

signedIntList
    : signedInt (COMMA signedInt)*
    ;

signedInt
    : (PLUS | MINUS)? INT_LITERAL
    ;

constantDecl
    : CONSTANT constGroup+
    ;

constGroup
    : idList (COLON typeSpec)? EQ expr SEMI
    ;

typeDecl
    : TYPE typeGroup+
    ;

typeGroup
    : ID EQ typeSpec SEMI
    ;

procedurePrototype
    : PROTOTYPE procedureHeader SEMI
    ;

procedureDecl
    : PROCEDURE procedureHeader SEMI localVarDecl* statement
    ;

procedureHeader
    : ID LPAREN paramList? RPAREN (COLON typeSpec)?
    ;

paramList
    : paramGroup (SEMI paramGroup)*
    ;

paramGroup
    : VAR? idList COLON typeSpec
    ;

localVarDecl
    : varDecl
    ;

externDecl
    : EXTERN
      ( CONSTANT externConstGroup+
      | VAR externVarGroup+
      | TYPE externTypeGroup+
      | procedurePrototype
      )
    ;

externConstGroup
    : idList COLON typeSpec SEMI
    ;

externVarGroup
    : idList COLON typeSpec SEMI
    ;

externTypeGroup
    : ID EQ typeSpec SEMI
    ;

idList
    : ID (COMMA ID)*
    ;

// ---- types ----

typeSpec
    : baseType                                        # baseTypeAlt
    | OPAQUE                                          # opaqueTypeAlt
    | ID                                              # namedType
    | LBRACK regionRef RBRACK typeSpec                # arrayType
    | RECORD fieldDecl+ END                           # recordType
    | LPAREN enumItem (COMMA enumItem)* RPAREN         # enumType
    ;

baseType
    : INTEGER_T
    | UNSIGNED_T
    | CHAR_T
    | SHORTINT_T
    | LONGINT_T
    | FLOAT_T
    | DOUBLE_T
    | BOOLEAN_T
    | STRING_T
    ;

fieldDecl
    : idList COLON typeSpec SEMI
    ;

enumItem
    : ID (EQ expr)?
    ;

regionRef
    : ID                        // named region, e.g. "[R] float"
    | dimension (COMMA dimension)*   // indexed array dims, e.g. "[1..n] integer"
    ;

dimension
    : expr DOTDOT expr
    | expr
    ;

regionLiteral
    : LBRACK regionDimItem (COMMA regionDimItem)* RBRACK
    ;

regionDimItem
    : expr DOTDOT expr
    | COLONCOLON
    | expr
    ;

initializer
    : expr
    | LBRACK initItem (COMMA initItem)* COMMA? RBRACK
    ;

initItem
    : initializer
    ;

// ---- region scoping ----

regionSpec
    : ID
    | regionLiteral
    ;

regionScope
    : LBRACK regionSpec (WITH idList | WITHOUT idList)? RBRACK
    ;

// ---- statements ----

statement
    : block                                                # blockStmt
    | regionScope statement                                # regionScopedStmt
    | ifStatement                                           # ifStmt
    | whileStatement                                        # whileStmt
    | forStatement                                          # forStmt
    | repeatStatement                                       # repeatStmt
    | assignmentStatement                                   # assignStmt
    | procedureCallStatement                                # callStmt
    | returnStatement                                       # returnStmt
    | EXIT SEMI                                             # exitStmt
    | CONTINUE SEMI                                         # continueStmt
    | HALT LPAREN expr? RPAREN SEMI                         # haltStmt
    | WRITE LPAREN exprList RPAREN SEMI                     # writeStmt
    | WRITELN LPAREN exprList? RPAREN SEMI                  # writelnStmt
    | READ LPAREN exprList RPAREN SEMI                      # readStmt
    | WRAP LPAREN exprList RPAREN SEMI                      # wrapStmt
    | REFLECT LPAREN exprList RPAREN SEMI                   # reflectStmt
    | SEMI                                                  # nullStmt
    ;

block
    : BEGIN statement* END SEMI
    ;

ifStatement
    : IF LPAREN expr RPAREN THEN statement*
      (ELSIF LPAREN expr RPAREN THEN statement*)*
      (ELSE statement*)?
      END SEMI
    ;

whileStatement
    : WHILE LPAREN expr RPAREN DO statement* END SEMI
    ;

forStatement
    : FOR ID ASSIGNOP expr (TO | DOWNTO) expr (BY expr)? DO statement* END SEMI
    ;

repeatStatement
    : REPEAT statement* UNTIL LPAREN expr RPAREN SEMI
    ;

assignmentStatement
    : lvalue assignOp expr SEMI
    ;

assignOp
    : ASSIGNOP
    | PLUS_ASSIGN
    | MINUS_ASSIGN
    | STAR_ASSIGN
    | SLASH_ASSIGN
    | AND_ASSIGN
    | OR_ASSIGN
    ;

procedureCallStatement
    : ID LPAREN exprList? RPAREN SEMI
    ;

returnStatement
    : RETURN expr? SEMI
    ;

lvalue
    : ID lvalueSuffix*
    ;

lvalueSuffix
    : LBRACK exprList? RBRACK
    | DOT ID
    | AT CARET? ID
    ;

// ---- expressions ----

exprList
    : expr (COMMA expr)*
    ;

expr
    : reduceExpr                                   # reduceExprAlt
    | floodExpr                                     # floodExprAlt
    | (NOT_SYM | BANG) expr                         # notExpr
    | (PLUS | MINUS | TILDE | BNOT) expr             # unaryExpr
    | expr CARET expr                                # powExpr
    | expr op=(STAR | SLASH | MOD) expr              # mulExpr
    | expr op=(PLUS | MINUS) expr                    # addExpr
    | expr op=(LT | LE | GT | GE) expr                # relExpr
    | expr op=(EQ | NE) expr                          # eqExpr
    | expr op=(BAND | BOR | BXOR) expr                 # bitExpr
    | expr op=(AMP | AND_SYM) expr                     # andExpr
    | expr op=(PIPE | OR_SYM) expr                     # orExpr
    | primary                                        # primaryExpr
    ;

reduceExpr
    : reduceOperator LSHIFT regionScope? expr
    ;

reduceOperator
    : PLUS | MINUS | STAR | MIN | MAX | BAND | BOR | BXOR | AMP | PIPE | ID
    ;

floodExpr
    : RSHIFT regionScope expr
    ;

primary
    : INT_LITERAL
    | FLOAT_LITERAL
    | STRING_LITERAL
    | TRUE
    | FALSE
    | ID primarySuffix*
    | LPAREN expr RPAREN
    | LBRACK exprList? RBRACK
    ;

primarySuffix
    : LBRACK exprList? RBRACK
    | DOT ID
    | AT CARET? ID
    | LPAREN exprList? RPAREN
    ;
