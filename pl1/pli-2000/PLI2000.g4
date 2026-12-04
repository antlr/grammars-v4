/*
 * Experimental syntax grammar for the subset implemented by PLI-2000.
 * Derived from Compiler Source/PASS1.C, TOKENS.H and SCANNER.C.
 * Semantic validation, preprocessing and the compiler's contextual keyword
 * disambiguation are not represented here.
 */
grammar PLI2000;
options { caseInsensitive = true; }

program : procedure EOF ;
procedure : name ':' ('PROC' | 'PROCEDURE') parameters? procedureOptions?
            returnsClause? 'RECURSIVE'? ';' statement* 'END' name? ';' ;
parameters : '(' name (',' name)* ')' ;
procedureOptions : 'OPTIONS' '(' name (',' name)* ')' ;
returnsClause : 'RETURNS' '(' attributes ')' ;

statement
    : procedure | beginBlock | doBlock | selectBlock | ifStatement
    | declaration | assignment | callStatement | returnStatement
    | gotoStatement | signalStatement | onStatement
    | allocateStatement | freeStatement | ioStatement
    | 'STOP' ';' | 'LEAVE' name? ';' | ';' | name ':' statement
    ;
beginBlock : 'BEGIN' ';' statement* 'END' name? ';' ;
doBlock : 'DO' doControl? ';' statement* 'END' name? ';' ;
doControl
    : 'LOOP'
    | 'WHILE' '(' expression ')' ('UNTIL' '(' expression ')')?
    | 'UNTIL' '(' expression ')'
    | reference '=' expression ('REPEAT' expression | 'TO' expression ('BY' expression)?
      | 'BY' expression ('TO' expression)?)?
      (('WHILE' | 'UNTIL') '(' expression ')')*
    ;
selectBlock : 'SELECT' ('(' expression ')')? ';'
              ('WHEN' '(' expressionList ')' statement)*
              (('OTHERWISE' | 'OTHER') statement)? 'END' name? ';' ;
ifStatement : 'IF' expression 'THEN' statement ('ELSE' statement)? ;

declaration : ('DCL' | 'DECLARE') declarator (',' declarator)* ';' ;
declarator : NUMBER? (nameList | name) dimension* attributes? ;
nameList : '(' name (',' name)* ')' ;
dimension : '(' bound (',' bound)* ')' ;
bound : expression (':' expression)? ;
attributes : attribute+ ;
attribute
    : ('BIN' | 'BINARY' | 'DEC' | 'DECIMAL' | 'CHAR' | 'CHARACTER'
       | 'BIT' | 'PIC' | 'PICTURE') (STRING | '(' ('*' | expressionList)? ')')?
    | ('FIXED' | 'FLOAT' | 'VARYING' | 'VARIABLE' | 'STATIC'
       | 'AUTOMATIC' | 'VAR' | 'PTR' | 'BUILTIN' | 'DEF' | 'EXT' | 'BASED' | 'DEFINED' | 'POINTER' | 'FILE'
       | 'ENTRY' | 'ALIGNED' | 'UNALIGNED' | 'VOLATILE' | 'INTERNAL'
       | 'EXTERNAL' | 'INITIAL' | 'LIKE' | 'RETURNS' | 'RECURSIVE')
      ('(' attributeArguments? ')')?
    ;
attributeArguments : attributeArgument (',' attributeArgument)* ;
attributeArgument : attributes | expression ;

assignment : reference '=' expression (',' 'BY' 'NAME')? ';' ;
callStatement : 'CALL' reference ';' ;
returnStatement : 'RETURN' ('(' expression ')')? ';' ;
gotoStatement : ('GO' 'TO' | 'GOTO') name ';' ;
signalStatement : 'SIGNAL' name ('(' expressionList? ')')? ';' ;
onStatement : 'ON' name ('(' expressionList? ')')? statement ;
allocateStatement : 'ALLOCATE' reference 'SET' '(' reference ')' ';' ;
freeStatement : 'FREE' reference (',' reference)* ';' ;
ioStatement
    : ('PUT' | 'GET') ioOption*
      ('LIST' '(' ioItems? ')' | 'EDIT' '(' ioItems? ')' '(' formatItems? ')')? ';'
    | 'OPEN' ioOption+ (',' ioOption+)* ';'
    | 'CLOSE' ioOption (',' ioOption)* ';'
    | ('READ' | 'WRITE' | 'REWRITE' | 'DELETE') ioOption+ ';'
    ;
ioOption
    : ('FILE' | 'STRING' | 'FROM' | 'INTO' | 'KEY' | 'KEYTO'
       | 'KEYFROM' | 'SIZETO' | 'SET' | 'SKIP' | 'LINE' | 'COLUMN'
       | 'TAB' | 'PAGE' | 'TITLE' | 'LINESIZE' | 'PAGESIZE')
      ('(' expressionList? ')')?
    | 'RECORD' | 'STREAM' | 'INPUT' | 'OUTPUT' | 'UPDATE'
    | 'DIRECT' | 'SEQUENTIAL' | 'FLOATING' | 'PRINT' | 'NONPRINT' | 'KEYED'
    ;
ioItems : ioItem (',' ioItem)* ;
ioItem : '(' ioItems 'DO' doControl ')' | expression ;
formatItems : formatItem (',' formatItem)* ;
formatItem : NUMBER? name (STRING | '(' expressionList? ')')? | '(' NUMBER ')' formatItem | '(' formatItems ')' ;

expressionList : expression (',' expression)* ;
expression
    : ('+' | '-' | '^') expression
    | expression ('**' | '*' | '/') expression
    | expression ('+' | '-' | '||') expression
    | expression ('=' | '^=' | '<' | '>' | '<=' | '>=' | '^<' | '^>') expression
    | expression '&' expression
    | expression '|' expression
    | '(' expression ')'
    | reference
    ;
reference : reference ('->' | '.') (name | NUMBER) subscripts*
          | reference subscripts | name | literal ;
subscripts : '(' expressionList? ')' ;
literal : STRING | NUMBER | '.' NUMBER | BITSTRING ;

/* PLI-2000 allows many keywords in identifier positions. */
name : ID | keyword ;
keyword
    : 'PROC' | 'PROCEDURE' | 'OPTIONS' | 'RETURNS' | 'RECURSIVE'
    | 'END' | 'BEGIN' | 'DO' | 'LOOP' | 'WHILE' | 'UNTIL'
    | 'TO' | 'BY' | 'SELECT' | 'WHEN' | 'OTHERWISE' | 'OTHER' | 'IF'
    | 'THEN' | 'ELSE' | 'DCL' | 'DECLARE' | 'CALL' | 'RETURN'
    | 'GO' | 'GOTO' | 'SIGNAL' | 'ON' | 'ALLOCATE' | 'FREE'
    | 'STOP' | 'LEAVE' | 'PUT' | 'GET' | 'OPEN' | 'CLOSE'
    | 'READ' | 'WRITE' | 'REWRITE' | 'DELETE' | 'FILE'
    | 'STRING' | 'FROM' | 'INTO' | 'KEY' | 'KEYTO' | 'KEYFROM'
    | 'SIZETO' | 'SET' | 'SKIP' | 'LINE' | 'COLUMN' | 'TAB' | 'PAGE'
    | 'TITLE' | 'LINESIZE' | 'PAGESIZE' | 'LIST' | 'EDIT'
    | 'RECORD' | 'STREAM' | 'INPUT' | 'OUTPUT' | 'UPDATE'
    | 'DIRECT' | 'SEQUENTIAL' | 'FLOATING' | 'PRINT' | 'NONPRINT'
    | 'KEYED' | 'BUILTIN' | 'DEF' | 'EXT' | 'REPEAT' | 'BIN' | 'BINARY' | 'DEC' | 'DECIMAL'
    | 'CHAR' | 'CHARACTER' | 'BIT' | 'PIC' | 'PICTURE'
    | 'FIXED' | 'FLOAT' | 'VARYING' | 'VARIABLE' | 'STATIC'
    | 'AUTOMATIC' | 'VAR' | 'PTR' | 'BASED' | 'DEFINED' | 'POINTER' | 'ENTRY'
    | 'ALIGNED' | 'UNALIGNED' | 'VOLATILE' | 'INTERNAL'
    | 'EXTERNAL' | 'INITIAL' | 'LIKE' | 'NAME'
    ;

PREPROCESSOR : '%' ~[;]* ';' -> skip ;
BITSTRING : '\'' ('\'\'' | ~'\'')* '\'' 'B' ;
STRING : '\'' ('\'\'' | ~'\'')* '\'' ;
NUMBER : [0-9]+ ('.' [0-9]*)? ('E' [+-]? [0-9]+)? ;
ID : [a-z_$#@] [a-z_0-9$#@]* ;
COMMENT : '/*' (COMMENT | .)*? '*/' -> skip ;
WS : [ \t\r\n\u001a]+ -> skip ;
