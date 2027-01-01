/*
 Grammar for the classic S programming language (Bell Labs, 1976), as
 described in "The New S Language" (Becker, Chambers & Wilks, 1988) and the
 "S3"/"S4" era "Programming with Data" / "Statistical Models in S" books.

 This is NOT a grammar for R (see ../r/R.g4 in this repository for that).
 R later cloned S's surface syntax, but this grammar targets the original
 S language on its own terms; see README.md for the scope and the specific
 differences from the repository's existing R grammar.

 Scope notes (see README.md "Notes" for the full list):
  - Physical newlines are treated as insignificant whitespace; statements
    are separated with ';'. Real S/R use newlines as contextual statement
    terminators, which requires a second filtering pass (see R's
    RFilter.g4); this grammar deliberately simplifies that away.
  - Per classic (pre-1988) S lexical rules, '_' is the (deprecated) old-style
    assignment operator, not a legal identifier character.
*/

grammar S;

program
    : SEMI* (statement (SEMI+ statement)*)? SEMI* EOF
    ;

statement
    : expr
    ;

block
    : LBRACE SEMI* (statement (SEMI+ statement)*)? SEMI* RBRACE
    ;

expr
    : expr LBRACKET2 exprList? RBRACKET2             # DoubleIndex
    | expr LBRACKET exprList? RBRACKET                # Index
    | expr DOLLAR identifier                          # Component
    | (PLUS | MINUS) expr                             # UnarySign
    | NOT expr                                        # Not
    | <assoc = right> expr CARET expr                 # Power
    | expr COLON expr                                 # Range
    | expr USEROP expr                                # UserOp
    | expr (STAR | SLASH) expr                        # MulDiv
    | expr (PLUS | MINUS) expr                         # AddSub
    | expr (EQEQ | NE | LE | GE | LT | GT) expr        # Compare
    | expr (AND | AND2) expr                           # And
    | expr (OR | OR2) expr                              # Or
    | TILDE expr                                       # FormulaPrefix
    | expr TILDE expr                                   # FormulaInfix
    | <assoc = right> expr (LARROW | EQ | UNDERSCORE) expr   # Assign
    | <assoc = right> expr SUPERLARROW expr             # SuperAssign
    | expr RARROW expr                                  # RightAssign
    | expr SUPERRARROW expr                              # SuperRightAssign
    | FUNCTION LPAREN formList? RPAREN expr              # FuncDef
    | IF LPAREN expr RPAREN expr (ELSE expr)?            # IfExpr
    | FOR LPAREN IDENTIFIER IN expr RPAREN expr          # ForExpr
    | WHILE LPAREN expr RPAREN expr                      # WhileExpr
    | REPEAT expr                                        # RepeatExpr
    | BREAK                                              # BreakExpr
    | NEXT                                               # NextExpr
    | block                                              # BlockExpr
    | identifier LPAREN argList? RPAREN                  # Call
    | LPAREN expr RPAREN                                 # Paren
    | identifier                                          # VarRef
    | constant                                            # ConstExpr
    ;

formList
    : formItem (COMMA formItem)*
    ;

formItem
    : IDENTIFIER (EQ expr)?
    ;

argList
    : arg (COMMA arg)*
    ;

arg
    : IDENTIFIER EQ expr
    | expr
    ;

exprList
    : expr (COMMA expr)*
    ;

identifier
    : IDENTIFIER
    ;

constant
    : NUMBER
    | STRING
    | TRUE
    | FALSE
    | NA
    | NULL_
    | INF
    | NAN_
    ;

// ---------------- Lexer ----------------

FUNCTION : 'function' ;
IF        : 'if' ;
ELSE      : 'else' ;
FOR       : 'for' ;
WHILE     : 'while' ;
REPEAT    : 'repeat' ;
BREAK     : 'break' ;
NEXT      : 'next' ;
IN        : 'in' ;
TRUE      : 'TRUE' | 'T' ;
FALSE     : 'FALSE' | 'F' ;
NA        : 'NA' ;
NULL_     : 'NULL' ;
INF       : 'Inf' ;
NAN_      : 'NaN' ;

SUPERLARROW   : '<<-' ;
LARROW        : '<-' ;
SUPERRARROW   : '->>' ;
RARROW        : '->' ;
LE            : '<=' ;
GE            : '>=' ;
EQEQ          : '==' ;
NE            : '!=' ;
AND2          : '&&' ;
OR2           : '||' ;
LT            : '<' ;
GT            : '>' ;
EQ            : '=' ;
UNDERSCORE    : '_' ;
AND           : '&' ;
OR            : '|' ;
NOT           : '!' ;
PLUS          : '+' ;
MINUS         : '-' ;
STAR          : '*' ;
SLASH         : '/' ;
CARET         : '^' ;
COLON         : ':' ;
TILDE         : '~' ;
DOLLAR        : '$' ;
COMMA         : ',' ;
SEMI          : ';' ;
LBRACKET2     : '[[' ;
RBRACKET2     : ']]' ;
LBRACKET      : '[' ;
RBRACKET      : ']' ;
LPAREN        : '(' ;
RPAREN        : ')' ;
LBRACE        : '{' ;
RBRACE        : '}' ;

// a %op% style user-defined infix operator, e.g. %%, %/%, %in%, %o%
USEROP
    : '%' ~[%\r\n]* '%'
    ;

NUMBER
    : DIGIT+ ('.' DIGIT*)? EXPONENT?
    | '.' DIGIT+ EXPONENT?
    ;

fragment EXPONENT
    : [eE] [+-]? DIGIT+
    ;

fragment DIGIT
    : [0-9]
    ;

STRING
    : '"' (ESC | ~["\\\r\n])* '"'
    | '\'' (ESC | ~['\\\r\n])* '\''
    ;

fragment ESC
    : '\\' .
    ;

// classic S identifiers: letters, digits, '.'; may not contain '_' since
// '_' is the old-style assignment operator. Must not start with a digit.
IDENTIFIER
    : [a-zA-Z.] [a-zA-Z0-9.]*
    ;

COMMENT
    : '#' ~[\r\n]* -> skip
    ;

NEWLINE
    : '\r'? '\n' -> skip
    ;

WS
    : [ \t]+ -> skip
    ;
