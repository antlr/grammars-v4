/*
 * Decaf grammar (SFU CMPT-379 teaching-compiler variant).
 *
 * Based on "Decaf Language Definition", Anoop Sarkar, September 13, 2010,
 * https://www.cs.sfu.ca/~anoop/courses/CMPT-379-Fall-2010/decafspec.pdf
 * (local copy saved at docs/decafspec.pdf).
 *
 * A Decaf program is a single class declaration with field and method
 * declarations (Section 5, "Reference Grammar"). The keywords `extends`,
 * `new`, and `null` are reserved by the spec for future extension and do
 * not appear anywhere else in the language definition, so there is no
 * inheritance, object instantiation, or null literal to parse (Section 4.1).
 */
grammar decaf;

program
    : 'class' className '{' fieldDecl* methodDecl* '}' EOF
    ;

className
    : Identifier
    ;

fieldDecl
    : type fieldVar (',' fieldVar)* ';'
    | type Identifier '=' constant ';'
    ;

fieldVar
    : Identifier ('[' IntConstant ']')?
    ;

methodDecl
    : (type | 'void') Identifier '(' paramList? ')' block
    ;

paramList
    : param (',' param)*
    ;

param
    : type Identifier
    ;

block
    : '{' varDecl* statement* '}'
    ;

varDecl
    : type Identifier (',' Identifier)* ';'
    ;

type
    : 'int'
    | 'bool'
    ;

statement
    : assign ';'                                            # assignStatement
    | methodCall ';'                                         # methodCallStatement
    | 'if' '(' expr ')' thenBlock=block ('else' elseBlock=block)?  # ifStatement
    | 'while' '(' expr ')' block                             # whileStatement
    | 'for' '(' assign (',' assign)* ';' expr ';' assign (',' assign)* ')' block  # forStatement
    | 'return' expr? ';'                                     # returnStatement
    | 'break' ';'                                            # breakStatement
    | 'continue' ';'                                         # continueStatement
    | block                                                  # blockStatement
    ;

assign
    : lvalue '=' expr
    ;

methodCall
    : methodName '(' (expr (',' expr)*)? ')'                           # callMethod
    | 'callout' '(' StringConstant (',' calloutArg (',' calloutArg)*)? ')'  # callout
    ;

methodName
    : Identifier
    ;

calloutArg
    : expr
    | StringConstant
    ;

lvalue
    : Identifier ('[' expr ']')?
    ;

expr
    : lvalue                                       # lvalueExpr
    | methodCall                                   # methodCallExpr
    | constant                                     # constantExpr
    | '(' expr ')'                                 # parenExpr
    | '-' expr                                     # unaryMinusExpr
    | '!' expr                                     # notExpr
    | expr op=('*' | '/') expr                     # mulDivExpr
    | expr op=('+' | '-') expr                     # addSubExpr
    | expr op='%' expr                             # modExpr
    | expr op=('<<' | '>>' | 'rot') expr           # shiftRotExpr
    | expr op=('<' | '<=' | '>=' | '>') expr       # relExpr
    | expr op=('==' | '!=') expr                   # eqExpr
    | expr op='&&' expr                            # andExpr
    | expr op='||' expr                            # orExpr
    ;

constant
    : IntConstant
    | CharConstant
    | boolConstant
    ;

boolConstant
    : 'true'
    | 'false'
    ;

// --- Lexer ---------------------------------------------------------------

Identifier
    : [a-zA-Z_] [a-zA-Z_0-9]*
    ;

IntConstant
    : '0x' [0-9a-fA-F]+
    | [0-9]+
    ;

CharConstant
    : '\'' (EscapeSequence | ~['\\\r\n]) '\''
    ;

StringConstant
    : '"' (EscapeSequence | ~["\\\r\n])* '"'
    ;

fragment EscapeSequence
    : '\\' [tvrnafb\\'"]
    ;

LineComment
    : '//' ~[\r\n]*
      -> skip
    ;

WS
    : [ \t\u000B\f\r\n]+
      -> skip
    ;
