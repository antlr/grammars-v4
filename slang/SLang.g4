/*
 Grammar for S-Lang, John E. Davis's embeddable, C-like interpreted
 extension/scripting language (not to be confused with any statistical
 language). S-Lang is used, among other places, to script the `slrn`
 newsreader and the `jed` text editor.

 This is NOT a grammar for the Bell Labs statistical language "S" (see
 ../s-lang-bell-labs/S.g4 in this repository for that one) and NOT a
 grammar for R (see ../r/R.g4). See README.md for the full disambiguation
 between S-Lang, S, and R.

 Scope notes (see README.md "Notes" for the full list):
  - This grammar covers the common, everyday subset of S-Lang syntax used
    in scripts: function definitions, variable declarations, control flow
    (if/else, while, do-while, for, foreach), arrays, structs/typedefs,
    expressions and operators, and both comment styles ('%' line comments
    and C-style block comments).
  - S-Lang's full type-annotation/typecast syntax, namespaces, and some of
    the more obscure stack-manipulation idioms are intentionally scoped out
    to keep the grammar focused on the mainstream scripting subset that
    the example corpus exercises.
*/

grammar SLang;

program
    : statement* EOF
    ;

statement
    : defineFunction
    | variableDecl
    | typedefStmt
    | ifStmt
    | whileStmt
    | doWhileStmt
    | forStmt
    | forEachStmt
    | returnStmt
    | breakStmt
    | continueStmt
    | block
    | exprStmt
    | SEMI
    ;

defineFunction
    : DEFINE IDENTIFIER LPAREN paramList? RPAREN block
    ;

paramList
    : IDENTIFIER (COMMA IDENTIFIER)*
    ;

variableDecl
    : declModifier+ declarator (COMMA declarator)* SEMI
    ;

declModifier
    : VARIABLE
    | STATIC
    | PRIVATE
    | PUBLIC
    ;

declarator
    : IDENTIFIER (ASSIGN expr)?
    ;

typedefStmt
    : TYPEDEF STRUCT LBRACE fieldList RBRACE IDENTIFIER SEMI
    ;

fieldList
    : IDENTIFIER (COMMA IDENTIFIER)*
    ;

ifStmt
    : IF LPAREN expr RPAREN statement (ELSE statement)?
    ;

whileStmt
    : WHILE LPAREN expr RPAREN statement
    ;

doWhileStmt
    : DO statement WHILE LPAREN expr RPAREN SEMI
    ;

forStmt
    : FOR LPAREN forInit? SEMI expr? SEMI exprList? RPAREN statement
    ;

forInit
    : VARIABLE declarator (COMMA declarator)*
    | exprList
    ;

forEachStmt
    : FOREACH expr (USING LPAREN exprList RPAREN)? statement
    ;

returnStmt
    : RETURN expr? SEMI
    ;

breakStmt
    : BREAK SEMI
    ;

continueStmt
    : CONTINUE SEMI
    ;

block
    : LBRACE statement* RBRACE
    ;

exprStmt
    : expr SEMI
    ;

exprList
    : expr (COMMA expr)*
    ;

expr
    : expr LBRACKET exprList? RBRACKET                        # Index
    | expr DOT IDENTIFIER                                      # FieldAccess
    | expr LPAREN exprList? RPAREN                             # Call
    | expr (INC | DEC)                                          # PostIncDec
    | (INC | DEC) expr                                          # PreIncDec
    | (PLUS | MINUS | NOT | BNOT) expr                          # Unary
    | <assoc = right> expr CARET expr                           # Power
    | expr (STAR | SLASH | MOD) expr                            # MulDiv
    | expr (PLUS | MINUS) expr                                  # AddSub
    | expr (SHL | SHR) expr                                     # Shift
    | expr (LT | GT | LE | GE) expr                              # Compare
    | expr (EQ | NE) expr                                        # Equality
    | expr BAND expr                                             # BitAnd
    | expr BXOR expr                                             # BitXor
    | expr BOR expr                                              # BitOr
    | expr AND expr                                              # LogAnd
    | expr OR expr                                               # LogOr
    | expr QUESTION expr COLON expr                              # Ternary
    | <assoc = right> expr assignOp expr                         # Assign
    | LBRACKET exprList? RBRACKET                                # ArrayLiteral
    | STRUCT LBRACE fieldList RBRACE                             # StructLiteral
    | AT IDENTIFIER                                              # FuncRef
    | BAND IDENTIFIER                                            # FuncRefAmp
    | DOLLAR INT                                                 # StackRef
    | IDENTIFIER                                                 # Id
    | INT                                                        # IntLit
    | FLOAT                                                      # FloatLit
    | STRING                                                     # StringLit
    | CHAR                                                       # CharLit
    | NULLTOK                                                    # NullLit
    | LPAREN expr RPAREN                                         # Paren
    ;

assignOp
    : ASSIGN
    | PLUSASSIGN
    | MINUSASSIGN
    | STARASSIGN
    | SLASHASSIGN
    ;

// Keywords
DEFINE: 'define';
VARIABLE: 'variable';
STATIC: 'static';
PRIVATE: 'private';
PUBLIC: 'public';
IF: 'if';
ELSE: 'else';
WHILE: 'while';
DO: 'do';
FOR: 'for';
FOREACH: 'foreach';
USING: 'using';
RETURN: 'return';
BREAK: 'break';
CONTINUE: 'continue';
STRUCT: 'struct';
TYPEDEF: 'typedef';
NULLTOK: 'NULL';
MOD: 'mod';

// Punctuation / operators
LBRACE: '{';
RBRACE: '}';
LPAREN: '(';
RPAREN: ')';
LBRACKET: '[';
RBRACKET: ']';
SEMI: ';';
COMMA: ',';
DOT: '.';
AT: '@';
DOLLAR: '$';
QUESTION: '?';
COLON: ':';

INC: '++';
DEC: '--';
PLUSASSIGN: '+=';
MINUSASSIGN: '-=';
STARASSIGN: '*=';
SLASHASSIGN: '/=';
SHL: '<<';
SHR: '>>';
EQ: '==';
NE: '!=';
LE: '<=';
GE: '>=';
AND: '&&';
OR: '||';
PLUS: '+';
MINUS: '-';
STAR: '*';
SLASH: '/';
CARET: '^';
NOT: '!';
BNOT: '~';
BAND: '&';
BOR: '|';
BXOR: 'xor';
LT: '<';
GT: '>';
ASSIGN: '=';

IDENTIFIER
    : [a-zA-Z_] [a-zA-Z_0-9]*
    ;

INT
    : [0-9]+
    | '0' [xX] [0-9a-fA-F]+
    ;

FLOAT
    : [0-9]+ '.' [0-9]* EXPONENT?
    | '.' [0-9]+ EXPONENT?
    | [0-9]+ EXPONENT
    ;

fragment EXPONENT
    : [eE] [+-]? [0-9]+
    ;

STRING
    : '"' ( ESC | ~["\\] )* '"'
    ;

CHAR
    : '\'' ( ESC | ~['\\] ) '\''
    ;

fragment ESC
    : '\\' .
    ;

LINE_COMMENT
    : '%' ~[\r\n]* -> skip
    ;

BLOCK_COMMENT
    : '/*' .*? '*/' -> skip
    ;

WS
    : [ \t\r\n]+ -> skip
    ;
