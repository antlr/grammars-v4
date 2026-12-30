/*
NewtonScript grammar for ANTLR4.

NewtonScript is the prototype-based, frame-oriented scripting language that
Apple Computer created in 1993 for the Newton MessagePad PDA platform. This
grammar covers the language described in "The NewtonScript Programming
Language" (Apple Computer, Inc., 1996): frame and array literals, prototype
("_proto") and parent ("_parent") inheritance via ordinary frame slots,
function ("func") literals, message-send operators (":" and ":?"), the
standard flow-of-control forms (if/then/else, loop, while, repeat/until,
for, foreach, break, return), local variable declarations, global function
and constant declarations, and the full NewtonScript operator set.

See newtonscript/README.md for the source of the language reference used
while writing this grammar, and newtonscript/docs/ for a local copy.
*/

grammar NewtonScript;

// ---------------------------------------------------------------------
// Parser rules
// ---------------------------------------------------------------------

program
    : topLevel? (SEMI topLevel?)* EOF
    ;

topLevel
    : expression
    ;

expression
    : atom                                                                      # atomExpr
    | expression DOT IDENTIFIER                                                 # slotAccessExpr
    | expression DOT LPAREN expression RPAREN                                   # pathAccessExpr
    | expression LBRACK expression RBRACK                                       # arrayAccessExpr
    | expression sendOp = (COLON | QCOLON) message = IDENTIFIER LPAREN argList? RPAREN  # receiverSendExpr
    | INHERITED sendOp = (COLON | QCOLON) message = IDENTIFIER LPAREN argList? RPAREN   # inheritedSendExpr
    | sendOp = (COLON | QCOLON) message = IDENTIFIER LPAREN argList? RPAREN             # implicitSendExpr
    | QUOTE expression                                                          # quoteExpr
    | MINUS expression                                                          # unaryMinusExpr
    | expression op = (SHL | SHR) expression                                    # shiftExpr
    | expression op = (STAR | SLASH | DIV | MOD) expression                     # mulExpr
    | expression op = (PLUS | MINUS) expression                                 # addExpr
    | expression op = (CONCAT | CONCATSP) expression                           # concatExpr
    | expression EXISTS                                                        # existsExpr
    | expression op = (LT | LE | GT | GE | EQ | NE) expression                  # relExpr
    | NOT expression                                                           # notExpr
    | expression op = (AND | OR) expression                                    # logicalExpr
    | <assoc = right> expression ASSIGN expression                             # assignExpr
    ;

atom
    : literal                                                                   # literalAtom
    | SELF                                                                      # selfAtom
    | IDENTIFIER LPAREN argList? RPAREN                                        # globalCallAtom
    | IDENTIFIER                                                               # identifierAtom
    | LPAREN expression RPAREN                                                 # parenAtom
    | arrayLiteral                                                             # arrayAtom
    | frameLiteral                                                             # frameAtom
    | funcExpr                                                                 # funcAtom
    | globalDecl                                                               # globalDeclAtom
    | callWithExpr                                                             # callWithAtom
    | localDecl                                                                # localDeclAtom
    | constantDecl                                                             # constantDeclAtom
    | ifExpr                                                                   # ifAtom
    | forExpr                                                                  # forAtom
    | foreachExpr                                                              # foreachAtom
    | loopExpr                                                                 # loopAtom
    | whileExpr                                                                # whileAtom
    | repeatExpr                                                               # repeatAtom
    | breakExpr                                                                # breakAtom
    | returnExpr                                                               # returnAtom
    | beginEndExpr                                                             # beginEndAtom
    ;

literal
    : INT
    | REAL
    | STRING
    | symbolLiteral
    | TRUE
    | NIL
    ;

symbolLiteral
    : IDENTIFIER
    | PIPE_SYMBOL
    ;

argList
    : expression (COMMA expression)*
    ;

arrayLiteral
    : LBRACK (classTag = IDENTIFIER COLON)? (expression (COMMA expression)* COMMA?)? RBRACK
    ;

frameLiteral
    : LBRACE (frameSlot (COMMA frameSlot)* COMMA?)? RBRACE
    ;

frameSlot
    : symbolLiteral COLON expression
    ;

funcExpr
    : FUNC NATIVE? name = IDENTIFIER? LPAREN paramList? RPAREN expression
    ;

paramList
    : param (COMMA param)*
    ;

param
    : paramType = (INT_TYPE | ARRAY_TYPE)? IDENTIFIER
    ;

globalDecl
    : GLOBAL IDENTIFIER LPAREN paramList? RPAREN expression
    ;

callWithExpr
    : CALL expression WITH LPAREN argList? RPAREN
    ;

localDecl
    : LOCAL localInit (COMMA localInit)*
    ;

localInit
    : paramType = (INT_TYPE | ARRAY_TYPE)? IDENTIFIER (ASSIGN expression)?
    ;

constantDecl
    : CONSTANT constInit (COMMA constInit)*
    ;

constInit
    : IDENTIFIER ASSIGN expression
    ;

ifExpr
    : IF test = expression THEN thenExpr = expression SEMI? (ELSE elseExpr = expression)?
    ;

forExpr
    : FOR counter = IDENTIFIER ASSIGN initial = expression TO final = expression (BY step = expression)? DO body = expression
    ;

foreachExpr
    : FOREACH first = IDENTIFIER (COMMA second = IDENTIFIER)? DEEPLY? IN source = expression (COLLECT | DO) body = expression
    ;

loopExpr
    : LOOP body = expression
    ;

whileExpr
    : WHILE cond = expression DO body = expression
    ;

repeatExpr
    : REPEAT expression (SEMI expression)* SEMI? UNTIL cond = expression
    ;

breakExpr
    : BREAK expression?
    ;

returnExpr
    : RETURN expression?
    ;

beginEndExpr
    : BEGIN expression (SEMI expression)* SEMI? END
    ;

// ---------------------------------------------------------------------
// Lexer rules
// ---------------------------------------------------------------------

FUNC: 'func';
NATIVE: 'native';
GLOBAL: 'global';
CALL: 'call';
WITH: 'with';
LOCAL: 'local';
CONSTANT: 'constant';
IF: 'if';
THEN: 'then';
ELSE: 'else';
FOR: 'for';
TO: 'to';
BY: 'by';
DO: 'do';
FOREACH: 'foreach';
DEEPLY: 'deeply';
IN: 'in';
COLLECT: 'collect';
LOOP: 'loop';
WHILE: 'while';
REPEAT: 'repeat';
UNTIL: 'until';
BREAK: 'break';
RETURN: 'return';
BEGIN: 'begin';
END: 'end';
SELF: 'self';
INHERITED: 'inherited';
TRUE: 'true';
NIL: 'nil';
NOT: 'not';
AND: 'and';
OR: 'or';
DIV: 'div';
MOD: 'mod';
INT_TYPE: 'int';
ARRAY_TYPE: 'array';

QCOLON: ':?';
ASSIGN: ':=';
SHL: '<<';
SHR: '>>';
LE: '<=';
GE: '>=';
NE: '<>';
CONCATSP: '&&';

DOT: '.';
COLON: ':';
LBRACK: '[';
RBRACK: ']';
LBRACE: '{';
RBRACE: '}';
LPAREN: '(';
RPAREN: ')';
COMMA: ',';
SEMI: ';';
QUOTE: '\'';
MINUS: '-';
PLUS: '+';
STAR: '*';
SLASH: '/';
CONCAT: '&';
LT: '<';
GT: '>';
EQ: '=';
EXISTS: 'exists';

REAL: DIGIT+ '.' DIGIT* (('e' | 'E') ('-' | '+')? DIGIT+)?;
INT: DIGIT+ | '0x' HEXDIGIT+;

STRING: '"' (ESCSEQ | ~["\\])* '"';

PIPE_SYMBOL: '|' (ESCSEQ | ~[|\\])* '|';

IDENTIFIER: ALPHA (ALPHA | DIGIT)*;

fragment ESCSEQ: '\\' . ;
fragment ALPHA: [A-Za-z_];
fragment DIGIT: [0-9];
fragment HEXDIGIT: [0-9A-Fa-f];

LINE_COMMENT: '//' ~[\r\n]* -> skip;
BLOCK_COMMENT: '/*' .*? '*/' -> skip;

WS: [ \t\r\n]+ -> skip;
