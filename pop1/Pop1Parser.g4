parser grammar Pop1Parser;
options { tokenVocab = Pop1Lexer; }

program
    : statement* EOF
    ;

statement
    : functionDef
    | conditional
    | assignment
    | REPEAT
    | expr
    ;

// "function <name> lambda <params> define <body> up" -- FUNCTION/LAMBDA
// introduce the header (name plus a plain space-separated parameter list,
// no parentheses), DEFINE begins the body, and UP -- Donald Michie's name
// for the reserved word that closes a function definition -- ends it.
functionDef
    : FUNCTION IDENTIFIER LAMBDA IDENTIFIER* DEFINE statement* UP
    ;

// "<expr> then <body> end" -- a conditional: if the reverse-Polish
// expression's result is true, run the body.
conditional
    : expr THEN statement* END
    ;

// "<expr> -> <variable>" -- the value produced by expr is pushed, then
// popped into the named variable.
assignment
    : expr ARROW IDENTIFIER
    ;

// A reverse-Polish sequence of one or more items. Whether a given item is a
// function application or a plain variable/value push is not distinguished
// syntactically -- see the file header.
expr
    : item+
    ;

item
    : IDENTIFIER
    | INT_LIT
    | QUOTED_LIT
    | STRING_LIT
    | PLUS
    | MINUS
    | listLiteral
    ;

// The "<< ... >>" item-macro surface syntax described in the essay (the
// direct ancestor of POP-11's "[% ... %]"), allowing a conventional
// infixed, parenthesised, comma-separated expression list to be built and
// pushed as a single list value.
listLiteral
    : LLIST (listElem (COMMA listElem)*)? RLIST
    ;

listElem
    : infixExpr
    ;

infixExpr
    : addExpr
    ;

addExpr
    : addExpr (PLUS | MINUS) mulExpr
    | mulExpr
    ;

mulExpr
    : mulExpr (STAR | SLASH) primary
    | primary
    ;

primary
    : LPAREN infixExpr RPAREN
    | funcCall
    | listLiteral
    | IDENTIFIER
    | INT_LIT
    | STRING_LIT
    ;

funcCall
    : IDENTIFIER LPAREN argList? RPAREN
    ;

argList
    : infixExpr (COMMA infixExpr)*
    ;
