/*
 * AppleScript grammar
 *
 * Covers a practical subset of AppleScript (1993), Apple's English-like
 * scripting language: variable assignment, tell blocks, if/else, the
 * repeat family, handlers, lists, records, operators, and the common
 * English-word comparison phrases. See README.md for the full scope.
 *
 * This grammar is offered under the same terms as the rest of the
 * grammars-v4 project (see repository LICENSE).
 */

grammar AppleScript;

// Entry point: a whole AppleScript script file.
program
    : NEWLINE* statementList? EOF
    ;

// Every statement is followed by one or more newlines, including the last
// one in a block -- this lets block constructs below simply require a
// NEWLINE+ before the block opens and then an optional statementList before
// their closing keyword, without needing a separate trailing-newline rule.
statementList
    : statement NEWLINE+ statementList
    | statement NEWLINE+
    ;

statement
    : handler
    | setStatement
    | globalStatement
    | tellStatement
    | ifStatement
    | repeatStatement
    | exitRepeatStatement
    | returnStatement
    | displayDialogStatement
    | displayNotificationStatement
    | sayStatement
    | beepStatement
    | logStatement
    | expression
    ;

// -------------------------------------------------------------------
// Handlers
// -------------------------------------------------------------------

handler
    : ('on' | 'to') handlerName paramList? NEWLINE+ statementList? 'end' handlerName?
    ;

handlerName
    : ID
    ;

paramList
    : '(' (ID (',' ID)*)? ')'
    ;

// -------------------------------------------------------------------
// Simple statements
// -------------------------------------------------------------------

setStatement
    : 'set' ID 'to' expression
    ;

globalStatement
    : 'global' ID (',' ID)*
    ;

exitRepeatStatement
    : 'exit' 'repeat'
    ;

returnStatement
    : 'return' expression?
    ;

sayStatement
    : 'say' expression
    ;

beepStatement
    : 'beep' expression?
    ;

logStatement
    : 'log' expression
    ;

displayDialogStatement
    : 'display' 'dialog' expression dialogOption*
    ;

dialogOption
    : 'with' 'title' expression
    | 'with' 'icon' expression
    | 'default' 'answer' expression
    | 'default' 'button' expression
    | 'buttons' braceExpr
    ;

displayNotificationStatement
    : 'display' 'notification' expression ('with' 'title' expression)?
    ;

// -------------------------------------------------------------------
// tell
// -------------------------------------------------------------------

tellStatement
    : 'tell' expression 'to' statement
    | 'tell' expression NEWLINE+ statementList? 'end' 'tell'
    ;

// -------------------------------------------------------------------
// if / else
// -------------------------------------------------------------------

ifStatement
    : 'if' expression 'then' statement elseClause?
    | 'if' expression 'then' NEWLINE+ statementList? elseIfClause* elseClause2? 'end' 'if'
    ;

elseClause
    : 'else' statement
    ;

elseIfClause
    : 'else' 'if' expression 'then' NEWLINE+ statementList?
    ;

elseClause2
    : 'else' NEWLINE+ statementList?
    ;

// -------------------------------------------------------------------
// repeat
// -------------------------------------------------------------------

repeatStatement
    : 'repeat' NEWLINE+ statementList? 'end' 'repeat'                                                     # repeatForever
    | 'repeat' expression 'times' NEWLINE+ statementList? 'end' 'repeat'                                   # repeatTimes
    | 'repeat' 'while' expression NEWLINE+ statementList? 'end' 'repeat'                                   # repeatWhile
    | 'repeat' 'until' expression NEWLINE+ statementList? 'end' 'repeat'                                   # repeatUntil
    | 'repeat' 'with' ID 'from' expression 'to' expression ('by' expression)? NEWLINE+ statementList? 'end' 'repeat' # repeatWithFromTo
    ;

// -------------------------------------------------------------------
// Expressions
// -------------------------------------------------------------------

expression
    : primary                                                    # primaryExpr
    | 'not' expression                                           # notExpr
    | '-' expression                                             # negExpr
    | expression op = ('*' | '/' | 'div' | 'mod') expression     # mulExpr
    | expression op = ('+' | '-') expression                     # addExpr
    | expression '&' expression                                  # concatExpr
    | expression compOp expression                               # compExpr
    | expression 'and' expression                                # andExpr
    | expression 'or' expression                                 # orExpr
    ;

compOp
    : '='
    | ('<>' | '≠')
    | '<='
    | '≤'
    | '>='
    | '≥'
    | '<'
    | '>'
    | 'is' 'equal' 'to'
    | 'is' 'not' 'equal' 'to'
    | 'is' 'greater' 'than' 'or' 'equal' 'to'
    | 'is' 'less' 'than' 'or' 'equal' 'to'
    | 'is' 'greater' 'than'
    | 'is' 'less' 'than'
    | 'is' 'not'
    | 'is'
    | 'does' 'not' 'contain'
    | 'contains'
    | 'starts' 'with'
    | 'ends' 'with'
    ;

primary
    : NUMBER
    | STRING
    | 'true'
    | 'false'
    | braceExpr
    | 'application' STRING
    | ID '(' argList? ')'
    | ID
    | '(' expression ')'
    ;

argList
    : expression (',' expression)*
    ;

// Both list literals ({1, 2, 3}) and record literals ({name:"Tom", age:30})
// share this rule; each element independently decides whether it is a
// plain value (list item) or a label:value pair (record field).
braceExpr
    : '{' '}'
    | '{' braceItem (',' braceItem)* '}'
    ;

braceItem
    : ID ':' expression
    | expression
    ;

// -------------------------------------------------------------------
// Lexer
// -------------------------------------------------------------------

ID
    : ALPHA (ALPHA | DIGIT)*
    ;

NUMBER
    : DIGIT+ ('.' DIGIT+)?
    | '.' DIGIT+
    ;

STRING
    : '"' ~["\r\n]* '"'
    ;

fragment ALPHA
    : [a-zA-Z_]
    ;

fragment DIGIT
    : [0-9]
    ;

LINE_COMMENT
    : '--' ~[\r\n]* -> channel(HIDDEN)
    ;

BLOCK_COMMENT
    : '(*' .*? '*)' -> channel(HIDDEN)
    ;

NEWLINE
    : ('\r'? '\n' | '\r')+
    ;

WHITESPACE
    : [ \t]+ -> channel(HIDDEN)
    ;
