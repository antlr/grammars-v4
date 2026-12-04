/*
 * PL/I General-purpose Subset (ANSI INCITS 74-1987 / X3.74-1987).
 * Independent ANTLR4 adaptation of chapter 2, Concrete Syntax.
 * CH and CL numbers below refer to the standard's production numbers.
 * This grammar checks concrete syntax only; chapter 3 constraints and
 * chapter 4 translation/validation require semantic analysis.
 */
grammar SubsetG;
options { caseInsensitive = true; }

/* CH1-18: translation units and executable units. */
translationUnit : (package_ | procedure) EOF ;
package_ : namedUnitPrefix packageStatement defineConstantStatement* packageMember+ ending ;
packageMember : declareStatement | procedure ;
procedure : namedUnitPrefix procedureStatement defineConstantStatement* unit* ending ;
unit : declareStatement | labeledFormatStatement | procedure | executableUnit ;
labeledFormatStatement : simpleStatementName formatStatement ;
executableUnit : statementName? (doGroup | selectGroup | onStatement | ifStatement | executableSingleStatement)
               | beginBlock ;
executableSingleStatement
    : allocateStatement | assignmentStatement | callStatement | closeStatement
    | deleteStatement | freeStatement | getStatement | gotoStatement
    | leaveStatement | nullStatement | openStatement | putStatement
    | readStatement | returnStatement | revertStatement | rewriteStatement
    | signalStatement | stopStatement | writeStatement
    ;
ifStatement : 'IF' expression 'THEN' executableUnit ('ELSE' executableUnit)? ;
doGroup : doStatement unit* ending ;
selectGroup : selectStatement whenStatement* otherwiseStatement? ending ;
whenStatement : 'WHEN' ('ANY' | 'ALL')? '(' expressionList ')' executableUnit ;
otherwiseStatement : 'OTHERWISE' executableUnit ;
beginBlock : blockPrefix? beginStatement defineConstantStatement* unit* ending ;
onStatement : 'ON' conditionNameList 'SNAP'? (executableSingleStatement | beginBlock | 'SYSTEM' ';') ;

/* CH19-25: condition prefixes and statement labels. */
/* In CH2/CH3/CH16, the bullet permits either order; [] makes a
 * component optional. CH2/CH3 require the simple statement name. */
namedUnitPrefix : simpleStatementName statementConditionPrefix?
                | statementConditionPrefix simpleStatementName ;
blockPrefix : simpleStatementName statementConditionPrefix?
            | statementConditionPrefix simpleStatementName? ;
statementConditionPrefix : '(' conditionPrefix (',' conditionPrefix)* ')' ':' ;
conditionPrefix : computationalCondition | disabledComputationalCondition ;
computationalCondition : 'CONVERSION' | 'FIXEDOVERFLOW' | 'OVERFLOW'
                       | 'SIZE' | 'UNDERFLOW' | 'ZERODIVIDE' ;
disabledComputationalCondition : 'NOCONVERSION' | 'NOFIXEDOVERFLOW'
                               | 'NOOVERFLOW' | 'NOSIZE' | 'NOUNDERFLOW'
                               | 'NOZERODIVIDE' ;
statementName : identifier ('(' signedInteger ')')? ':' ;
simpleStatementName : identifier ':' ;
signedInteger : ('+' | '-')? INTEGER ;

/* CH26-55: declarations and attributes. */
declareStatement : 'DECLARE' declarationList ';' ;
defineConstantStatement : 'DEFINE' 'CONSTANT' declarationList ';' ;
declarationList : declaration (',' declaration)* ;
declaration : INTEGER? (identifier | '(' declarationList ')') dimensionSuffix? attribute* ;
dimensionSuffix : '(' boundPair (',' boundPair)* ')' ;
boundPair : (extentExpression ':')? (extentExpression | '*') ;
extentExpression : expression ('REFER' '(' unsubscriptedReference ')')? ;
attribute
    : dataAttribute | 'AUTOMATIC' | 'BUILTIN' | 'BASED' ('(' reference ')')?
    | 'CONDITION' | 'CONSTANT' | 'DEFINED' '(' reference ')'
    | 'DIRECT' | environment | 'EXTERNAL' ('(' expression ')')?
    | 'INPUT' | initialAttribute | 'INTERNAL' | 'KEYED' | 'NONPRINT'
    | optionsAttribute | 'OUTPUT' | 'PARAMETER' | 'PRINT' | 'RECORD'
    | 'RESERVED' | 'SEQUENTIAL' | 'STATIC' | 'STREAM' | 'UPDATE'
    | 'VALUE' '(' expression ')' | 'VARIABLE'
    ;
dataAttribute
    : 'ALIGNED' | 'AREA' ('(' (extentExpression | '*') ')')?
    | 'BINARY' precision? | 'BIT' ('(' (extentExpression | '*') ')')?
    | 'DECIMAL' precision? | 'CHARACTER' ('(' (extentExpression | '*') ')')?
    | 'DIMENSION' dimensionSuffix? | 'ENTRY' ('(' descriptionList? ')')?
    | 'FILE' | 'FIXED' precision? | 'FLOAT' ('(' (INTEGER | identifier) ')')?
    | 'FORMAT' | 'LABEL' | 'MEMBER' | 'NONVARYING'
    | 'OFFSET' ('(' reference ')')? | 'PACKAGE' | 'PICTURE' STRING?
    | 'POINTER' | 'PRECISION' precision? | returnsDescriptor
    | 'STRUCTURE' | 'UNALIGNED' | 'UNION' | 'VARYING'
    ;
precision : '(' (INTEGER | identifier) (',' (INTEGER | identifier))? ')' ;
descriptionList : description (',' description)* ;
description : INTEGER? dimensionSuffix? dataAttribute+ ;
environment : 'ENVIRONMENT' '(' specificationText ')' ;
optionsAttribute : 'OPTIONS' '(' specificationText ')' ;
/* CH47 and CH49 explicitly leave these syntaxes implementation-defined. */
specificationText : (identifier | STRING | INTEGER) (','? (identifier | STRING | INTEGER))* ;
initialAttribute : 'INITIAL' ('(' initialElement (',' initialElement)* ')' arrayInit?)? ;
arrayInit : '(' '*' ')' (initialConstant | parenthesizedExpression) ;
initialElement : '*' | parenthesizedExpression | '(' expression ')'
               | '(' initialElement (',' initialElement)* ')'
               | initialConstant ;
initialConstant : ('+' | '-')? (STRING | BITSTRING | reference | NUMBER) ;

/* CH56-76: procedure, package, block, DO, SELECT, END. */
packageStatement : 'PACKAGE' (exportsOption | optionsAttribute)? ';' ;
exportsOption : 'EXPORTS' '(' ('*' | exportedEntry (',' exportedEntry)*) ')' ;
exportedEntry : identifier ('EXTERNAL' '(' expression ')')? ;
procedureStatement : 'PROCEDURE' entryInformation ';' ;
entryInformation : ('(' identifierList? ')')? (returnsDescriptor | optionsAttribute
                 | 'EXTERNAL' '(' expression ')' | 'RECURSIVE' | 'NONRECURSIVE')* ;
returnsDescriptor : 'RETURNS' ('(' descriptionList ')')? ;
identifierList : identifier (',' identifier)* ;
beginStatement : 'BEGIN' optionsAttribute? ';' ;
doStatement : 'DO' ('LOOP' | whileOption | untilOption | doSpec)? ';' ;
doSpec : reference '=' expression (toBy | repeatOption)? whileOption? untilOption? ;
toBy : toOption byOption? | byOption toOption? ;
toOption : 'TO' expression ;
byOption : 'BY' expression ;
whileOption : 'WHILE' '(' expression ')' ;
untilOption : 'UNTIL' '(' expression ')' ;
repeatOption : 'REPEAT' expression ;
selectStatement : 'SELECT' ('(' expression ')')? ';' ;
ending : statementName? 'END' identifier? ';' ;

/* CH77-95: control and storage. */
callStatement : 'CALL' reference ';' ;
returnStatement : 'RETURN' ('(' expression ')')? ';' ;
gotoStatement : ('GOTO' | 'GO' 'TO') reference ';' ;
leaveStatement : 'LEAVE' identifier? ';' ;
nullStatement : ';' ;
revertStatement : 'REVERT' conditionNameList ';' ;
signalStatement : 'SIGNAL' conditionName ';' ;
conditionNameList : conditionName (',' conditionName)* ;
conditionName : computationalCondition | namedIoCondition
              | 'CONDITION' '(' identifier ')' | 'AREA' | 'ERROR'
              | 'FINISH' | 'STORAGE' ;
namedIoCondition : ioCondition '(' reference ')' ;
ioCondition : 'BEGINPAGE' | 'ENDFILE' | 'ENDPAGE' | 'KEY'
            | 'RECORD' | 'TRANSMIT' | 'UNDEFINEDFILE' ;
stopStatement : 'STOP' ';' ;
assignmentStatement : reference '=' expression ';' ;
allocateStatement : 'ALLOCATE' allocation (',' allocation)* ';' ;
allocation : identifier setOption? inOption? ;
setOption : 'SET' '(' reference ')' ;
inOption : 'IN' '(' reference ')' ;
freeStatement : 'FREE' freeing (',' freeing)* ';' ;
freeing : (reference '->')? identifier inOption? ;

/* CH96-153: record/stream I/O and formats. */
openStatement : 'OPEN' singleOpening (',' singleOpening)* ';' ;
singleOpening : fileOption openingOption* ;
openingOption : titleOption | 'LINESIZE' '(' expression ')'
              | 'PAGESIZE' '(' expression ')' | 'STREAM' | 'RECORD'
              | 'INPUT' | 'OUTPUT' | 'UPDATE' | 'SEQUENTIAL' | 'DIRECT'
              | 'PRINT' | 'NONPRINT' | 'KEYED' | environment ;
fileOption : 'FILE' '(' reference ')' ;
titleOption : 'TITLE' '(' expression ')' ;
closeStatement : 'CLOSE' singleClosing (',' singleClosing)* ';' ;
singleClosing : fileOption environment? ;
deleteStatement : 'DELETE' fileOption keyOption? environment? ';' ;
readStatement : 'READ' fileOption
                ((intoOption (keyOption | keytoOption)? environment?)
                | (setOption sizetoOption? (keyOption | keytoOption)? environment?)) ';' ;
intoOption : 'INTO' '(' reference ')' ;
keyOption : 'KEY' '(' expression ')' ;
keytoOption : 'KEYTO' '(' reference ')' ;
rewriteStatement : 'REWRITE' fileOption (environment
                 | keyOption? fromOption environment?)? ';' ;
writeStatement : 'WRITE' fileOption fromOption keyfromOption? environment? ';' ;
fromOption : 'FROM' '(' reference ')' ;
keyfromOption : 'KEYFROM' '(' expression ')' ;
sizetoOption : 'SIZETO' '(' reference ')' ;
getStatement : 'GET' (fileOption? skipOption? inputSpecification?
                    | 'STRING' '(' expression ')' inputSpecification) ';' ;
putStatement : 'PUT' (fileOption? skipOption? lineOption? 'PAGE'? outputSpecification?
                    | 'STRING' '(' reference ')' outputSpecification) ';' ;
skipOption : 'SKIP' ('(' expression ')')? ;
lineOption : 'LINE' '(' expression ')' ;
inputSpecification : 'LIST' '(' inputTargetList ')'
                   | 'EDIT' editInputPair ;
inputTargetList : inputTarget (',' inputTarget)* ;
inputTarget : reference | '(' inputTargetList 'DO' doSpec ')' ;
editInputPair : '(' inputTargetList ')' '(' formatSpecificationList ')' ;
outputSpecification : 'LIST' '(' outputSourceList ')'
                    | 'EDIT' editOutputPair ;
outputSourceList : outputSource (',' outputSource)* ;
outputSource : expression | '(' outputSourceList 'DO' doSpec ')' ;
editOutputPair : '(' outputSourceList ')' '(' formatSpecificationList ')' ;
formatSpecificationList : formatSpecification (',' formatSpecification)* ;
formatSpecification : formatItem | formatIteration ;
formatIteration : (INTEGER | '(' expression ')')
                  (formatItem | '(' formatSpecificationList ')') ;
formatItem : 'F' '(' expression (',' expression)? ')'
           | 'E' '(' expression (',' expression)? ')'
           | 'P' STRING | 'A' ('(' expression ')')?
           | ('B' | 'B1' | 'B2' | 'B3' | 'B4') ('(' expression ')')?
           | 'L' | 'TAB' ('(' expression ')')? | 'LINE' '(' expression ')'
           | 'X' '(' expression ')' | 'SKIP' ('(' expression ')')?
           | 'COLUMN' '(' expression ')' | 'PAGE' | 'R' '(' identifier ')'
           ;
formatStatement : 'FORMAT' '(' formatSpecificationList ')' ';' ;

/* CH154-200: precedence and references. CH164 makes ** right associative. */
expression : expressionNine (('|:' | '!:' | '||:') expressionNine)* ;
expressionNine : expressionEight ('&:' expressionEight)* ;
expressionEight : expressionSeven (('|' | '!') expressionSeven)* ;
expressionSeven : expressionSix ('&' expressionSix)* ;
expressionSix : expressionFive (comparisonOperator expressionFive)* ;
comparisonOperator : '>' | '>=' | '=' | '<' | '<=' | '^>' | '^=' | '^<' ;
expressionFive : expressionFour ('||' expressionFour)* ;
expressionFour : expressionThree (('+' | '-') expressionThree)* ;
expressionThree : expressionTwo (('*' | '/') expressionTwo)* ;
expressionTwo : (('+' | '-' | '^') expressionTwo)
              | (expressionAtom ('**' expressionTwo)?) ;
expressionAtom : '(' expression ')' | reference | literal | enquiryReference ;
parenthesizedExpression : '(' expression ')' ;
reference : basicReference (('->' | '.') basicReference | arguments)* ;
basicReference : identifier (arguments? '.' identifier)* ;
arguments : '(' expressionList? ')' ;
unsubscriptedReference : identifier ('.' identifier)* ;
literal : NUMBER | INTEGER | STRING | BITSTRING ;
expressionList : expression (',' expression)* ;
enquiryReference : ('DECLARESIZE' '(:' identifier ':)')
                 | ('NULL' '(:' ('POINTER' | 'OFFSET' | 'ENTRY' | 'LABEL' | 'FILE') ':)')
                 | (('MAXVAL' | 'MINVAL' | 'EPSILON' | 'RADIX') '(:' description ':)')
                 ;
/* PL/I keywords are not reserved: they may occur where an identifier is
 * expected. ANTLR's implicit literal tokens otherwise hide those names. */
identifier : ID | keywordAsIdentifier ;
keywordAsIdentifier
    : 'A' | 'ALIGNED' | 'ALL' | 'ALLOCATE' | 'ANY' | 'AREA'
    | 'AUTOMATIC' | 'B' | 'B1' | 'B2' | 'B3' | 'B4' | 'BASED'
    | 'BEGIN' | 'BEGINPAGE' | 'BINARY' | 'BIT' | 'BUILTIN' | 'BY'
    | 'CALL' | 'CHARACTER' | 'CLOSE' | 'COLUMN' | 'CONDITION'
    | 'CONSTANT' | 'CONVERSION' | 'DECIMAL' | 'DECLARE'
    | 'DECLARESIZE' | 'DEFINE' | 'DEFINED' | 'DELETE' | 'DIMENSION'
    | 'DIRECT' | 'DO' | 'E' | 'EDIT' | 'ELSE' | 'END' | 'ENDFILE'
    | 'ENDPAGE' | 'ENTRY' | 'ENVIRONMENT' | 'EPSILON' | 'ERROR'
    | 'EXPORTS' | 'EXTERNAL' | 'F' | 'FILE' | 'FINISH' | 'FIXED'
    | 'FIXEDOVERFLOW' | 'FLOAT' | 'FORMAT' | 'FREE' | 'FROM'
    | 'GET' | 'GO' | 'GOTO' | 'IF' | 'IN' | 'INITIAL' | 'INPUT'
    | 'INTERNAL' | 'INTO' | 'KEY' | 'KEYED' | 'KEYFROM' | 'KEYTO'
    | 'L' | 'LABEL' | 'LEAVE' | 'LINE' | 'LINESIZE' | 'LIST'
    | 'LOOP' | 'MAXVAL' | 'MEMBER' | 'MINVAL' | 'NOCONVERSION'
    | 'NOFIXEDOVERFLOW' | 'NONPRINT' | 'NONRECURSIVE'
    | 'NONVARYING' | 'NOOVERFLOW' | 'NOSIZE' | 'NOUNDERFLOW'
    | 'NOZERODIVIDE' | 'NULL' | 'OFFSET' | 'ON' | 'OPEN'
    | 'OPTIONS' | 'OTHERWISE' | 'OUTPUT' | 'OVERFLOW' | 'P'
    | 'PACKAGE' | 'PAGE' | 'PAGESIZE' | 'PARAMETER' | 'PICTURE'
    | 'POINTER' | 'PRECISION' | 'PRINT' | 'PROCEDURE' | 'PUT'
    | 'R' | 'RADIX' | 'READ' | 'RECORD' | 'RECURSIVE' | 'REFER'
    | 'REPEAT' | 'RESERVED' | 'RETURN' | 'RETURNS' | 'REVERT'
    | 'REWRITE' | 'SELECT' | 'SEQUENTIAL' | 'SET' | 'SIGNAL'
    | 'SIZE' | 'SIZETO' | 'SKIP' | 'SNAP' | 'STATIC' | 'STOP'
    | 'STORAGE' | 'STREAM' | 'STRUCTURE' | 'SYSTEM' | 'TAB'
    | 'THEN' | 'TITLE' | 'TO' | 'TRANSMIT' | 'UNALIGNED'
    | 'UNDEFINEDFILE' | 'UNDERFLOW' | 'UNION' | 'UNTIL'
    | 'UPDATE' | 'VALUE' | 'VARIABLE' | 'VARYING' | 'WHEN'
    | 'WHILE' | 'WRITE' | 'X' | 'ZERODIVIDE'
    ;

/* CL1-24: low-level lexical syntax. Comments and whitespace are delimiters.
 * %INCLUDE is recognized but expansion and text-name lookup are outside the
 * context-free grammar (chapter 4 LOW-LEVEL-PARSE).
 */
INCLUDE_DIRECTIVE : '%INCLUDE' ~[;\r\n]* ';' -> skip ;
COMMENT : '/*' .*? '*/' -> skip ;
BITSTRING : '\'' ('\'\'' | ~'\'')* '\'' ('B' | 'B1' | 'B2' | 'B3' | 'B4') ;
STRING : '\'' ('\'\'' | ~'\'')* '\'' ;
NUMBER : (DIGIT+ '.' DIGIT* | '.' DIGIT+) ('E' [+-]? DIGIT+)?
       | DIGIT+ 'E' [+-]? DIGIT+ ;
INTEGER : DIGIT+ ;
ID : LETTER (LETTER | DIGIT | '-')* ;
WS : [ \t\r\n\f]+ -> skip ;
fragment LETTER : [A-Z] ;
fragment DIGIT : [0-9] ;
