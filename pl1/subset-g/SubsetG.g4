/*
 * PL/I General-purpose Subset (ANSI INCITS 74-1987 / X3.74-1987).
 * Independent ANTLR4 adaptation of chapter 2, Concrete Syntax.
 * CH and CL numbers below refer to the standard's production numbers.
 * A label identifies source production(s), not necessarily a 1:1 rule.
 * This grammar checks concrete syntax only; chapter 3 constraints and
 * chapter 4 translation/validation require semantic analysis.
 */


// $antlr-format alignColons hanging, alignSemicolons hanging, alignTrailingComments true, allowShortBlocksOnASingleLine true
// $antlr-format allowShortRulesOnASingleLine false, columnLimit 150, maxEmptyLinesToKeep 1, minEmptyLines 1, reflowComments false, useTab false

grammar SubsetG;

options {
    caseInsensitive = true;
}

/* CH1-18: translation units and executable units. */
// CH1
translationUnit
    : (package_ | procedure) EOF
    ;

// CH2
package_
    : namedUnitPrefix packageStatement defineConstantStatement* packageMember+ ending
    ;

// CH2, CH4 (package constraint helper)
packageMember
    : declareStatement
    | procedure
    ;

// CH3
procedure
    : namedUnitPrefix procedureStatement defineConstantStatement* unit* ending
    ;

// CH4
unit
    : declareStatement
    | labeledFormatStatement
    | procedure
    | executableUnit
    ;

// CH4, CH153 (helper)
labeledFormatStatement
    : simpleStatementName formatStatement
    ;

// CH5
executableUnit
    : statementName? (
        doGroup
        | selectGroup
        | onStatement
        | ifStatement
        | executableSingleStatement
    )
    | beginBlock
    ;

// CH6
executableSingleStatement
    : allocateStatement
    | assignmentStatement
    | callStatement
    | closeStatement
    | deleteStatement
    | freeStatement
    | getStatement
    | gotoStatement
    | leaveStatement
    | nullStatement
    | openStatement
    | putStatement
    | readStatement
    | returnStatement
    | revertStatement
    | rewriteStatement
    | signalStatement
    | stopStatement
    | writeStatement
    ;

// CH7-9 (combined)
ifStatement
    : 'IF' expression 'THEN' executableUnit ('ELSE' executableUnit)?
    ;

// CH10
doGroup
    : doStatement unit* ending
    ;

// CH11
selectGroup
    : selectStatement whenStatement* otherwiseStatement? ending
    ;

// CH12, CH14 (combined)
whenStatement
    : 'WHEN' ('ANY' | 'ALL')? '(' expressionList ')' executableUnit
    ;

// CH13, CH15 (combined)
otherwiseStatement
    : 'OTHERWISE' executableUnit
    ;

// CH16
beginBlock
    : blockPrefix? beginStatement defineConstantStatement* unit* ending
    ;

// CH17-18 (combined)
onStatement
    : 'ON' conditionNameList 'SNAP'? (executableSingleStatement | beginBlock | 'SYSTEM' ';')
    ;

/* CH19-25: condition prefixes and statement labels. */
/* In CH2/CH3/CH16, the bullet permits either order; [] makes a
 * component optional. CH2/CH3 require the simple statement name. */
// CH2-3 (unordered-prefix helper)
namedUnitPrefix
    : simpleStatementName statementConditionPrefix?
    | statementConditionPrefix simpleStatementName
    ;

// CH16 (unordered-prefix helper)
blockPrefix
    : simpleStatementName statementConditionPrefix?
    | statementConditionPrefix simpleStatementName?
    ;

// CH19
statementConditionPrefix
    : '(' conditionPrefix (',' conditionPrefix)* ')' ':'
    ;

// CH20
conditionPrefix
    : computationalCondition
    | disabledComputationalCondition
    ;

// CH21
computationalCondition
    : 'CONVERSION'
    | 'FIXEDOVERFLOW'
    | 'OVERFLOW'
    | 'SIZE'
    | 'UNDERFLOW'
    | 'ZERODIVIDE'
    ;

// CH22
disabledComputationalCondition
    : 'NOCONVERSION'
    | 'NOFIXEDOVERFLOW'
    | 'NOOVERFLOW'
    | 'NOSIZE'
    | 'NOUNDERFLOW'
    | 'NOZERODIVIDE'
    ;

// CH23
statementName
    : identifier ('(' signedInteger ')')? ':'
    ;

// CH24
simpleStatementName
    : identifier ':'
    ;

// CH25
signedInteger
    : ('+' | '-')? INTEGER
    ;

/* CH26-55: declarations and attributes. */
// CH26
declareStatement
    : 'DECLARE' declarationList ';'
    ;

// CH29
defineConstantStatement
    : 'DEFINE' 'CONSTANT' declarationList ';'
    ;

// CH26, CH29 (implicit -commalist)
declarationList
    : declaration (',' declaration)*
    ;

// CH27-28 (level collapsed)
declaration
    : INTEGER? (identifier | '(' declarationList ')') dimensionSuffix? attribute*
    ;

// CH31
dimensionSuffix
    : '(' boundPair (',' boundPair)* ')'
    ;

// CH32-34 (combined)
boundPair
    : (extentExpression ':')? (extentExpression | '*')
    ;

// CH35-36 (combined)
extentExpression
    : expression ('REFER' '(' unsubscriptedReference ')')?
    ;

// CH37
attribute
    : dataAttribute
    | 'AUTOMATIC'
    | 'BUILTIN'
    | 'BASED' ('(' reference ')')?
    | 'CONDITION'
    | 'CONSTANT'
    | 'DEFINED' '(' reference ')'
    | 'DIRECT'
    | environment
    | 'EXTERNAL' ('(' expression ')')?
    | 'INPUT'
    | initialAttribute
    | 'INTERNAL'
    | 'KEYED'
    | 'NONPRINT'
    | optionsAttribute
    | 'OUTPUT'
    | 'PARAMETER'
    | 'PRINT'
    | 'RECORD'
    | 'RESERVED'
    | 'SEQUENTIAL'
    | 'STATIC'
    | 'STREAM'
    | 'UPDATE'
    | 'VALUE' '(' expression ')'
    | 'VARIABLE'
    ;

// CH30, CH38-39, CH43, CH45 (attribute forms collapsed)
dataAttribute
    : 'ALIGNED'
    | 'AREA' ('(' (extentExpression | '*') ')')?
    | 'BINARY' precision?
    | 'BIT' ('(' (extentExpression | '*') ')')?
    | 'DECIMAL' precision?
    | 'CHARACTER' ('(' (extentExpression | '*') ')')?
    | 'DIMENSION' dimensionSuffix?
    | 'ENTRY' ('(' descriptionList? ')')?
    | 'FILE'
    | 'FIXED' precision?
    | 'FLOAT' ('(' (INTEGER | identifier) ')')?
    | 'FORMAT'
    | 'LABEL'
    | 'MEMBER'
    | 'NONVARYING'
    | 'OFFSET' ('(' reference ')')?
    | 'PACKAGE'
    | 'PICTURE' STRING?
    | 'POINTER'
    | 'PRECISION' precision?
    | returnsDescriptor
    | 'STRUCTURE'
    | 'UNALIGNED'
    | 'UNION'
    | 'VARYING'
    ;

// CH40-42 (combined)
precision
    : '(' (INTEGER | identifier) (',' (INTEGER | identifier))? ')'
    ;

// CH44 (implicit -commalist)
descriptionList
    : description (',' description)*
    ;

// CH44
description
    : INTEGER? dimensionSuffix? dataAttribute+
    ;

// CH46
environment
    : 'ENVIRONMENT' '(' specificationText ')'
    ;

// CH48
optionsAttribute
    : 'OPTIONS' '(' specificationText ')'
    ;

/* CH47 and CH49 explicitly leave these syntaxes implementation-defined. */
// CH47, CH49 (implementation-defined syntax helper)
specificationText
    : (identifier | STRING | INTEGER) (','? (identifier | STRING | INTEGER))*
    ;

// CH50
initialAttribute
    : 'INITIAL' ('(' (arrayInit | initialElement (',' initialElement)*) ')')?
    ;

// CH51
arrayInit
    : '(' '*' ')' (initialConstant | parenthesizedExpression)*
    ;

// CH52, CH55 (iteration expression collapsed)
initialElement
    : '*'
    | parenthesizedExpression
    | '(' expression ')'
    | '(' initialElement (',' initialElement)* ')'
    | initialConstant
    ;

// CH53-54 (combined)
initialConstant
    : ('+' | '-')? (STRING | BITSTRING | reference | NUMBER | INTEGER)
    ;

/* CH56-76: procedure, package, block, DO, SELECT, END. */
// CH56
packageStatement
    : 'PACKAGE' (exportsOption | optionsAttribute)? ';'
    ;

// CH57
exportsOption
    : 'EXPORTS' '(' ('*' | exportedEntry (',' exportedEntry)*) ')'
    ;

// CH58, CH63 (external name as expression)
exportedEntry
    : identifier ('EXTERNAL' '(' expression ')')?
    ;

// CH59
procedureStatement
    : 'PROCEDURE' entryInformation ';'
    ;

// CH60, CH63 (external name as expression)
entryInformation
    : ('(' identifierList? ')')? (
        returnsDescriptor
        | optionsAttribute
        | 'EXTERNAL' '(' expression ')'
        | 'RECURSIVE'
        | 'NONRECURSIVE'
    )*
    ;

// CH62
returnsDescriptor
    : 'RETURNS' ('(' descriptionList ')')?
    ;

// CH61 (implicit -commalist of parameter names)
identifierList
    : identifier (',' identifier)*
    ;

// CH64
beginStatement
    : 'BEGIN' optionsAttribute? ';'
    ;

// CH65
doStatement
    : 'DO' ('LOOP' | whileOption | untilOption | doSpec)? ';'
    ;

// CH66-67 (combined)
doSpec
    : reference '=' expression (toBy | repeatOption)? whileOption? untilOption?
    ;

// CH68
toBy
    : toOption byOption?
    | byOption toOption?
    ;

// CH69
toOption
    : 'TO' expression
    ;

// CH70
byOption
    : 'BY' expression
    ;

// CH71
whileOption
    : 'WHILE' '(' expression ')'
    ;

// CH72
untilOption
    : 'UNTIL' '(' expression ')'
    ;

// CH73
repeatOption
    : 'REPEAT' expression
    ;

// CH74
selectStatement
    : 'SELECT' ('(' expression ')')? ';'
    ;

// CH75-76 (combined)
ending
    : statementName? 'END' identifier? ';'
    ;

/* CH77-95: control and storage. */
// CH77
callStatement
    : 'CALL' reference ';'
    ;

// CH78
returnStatement
    : 'RETURN' ('(' expression ')')? ';'
    ;

// CH79
gotoStatement
    : ('GOTO' | 'GO' 'TO') reference ';'
    ;

// CH80
leaveStatement
    : 'LEAVE' identifier? ';'
    ;

// CH81
nullStatement
    : ';'
    ;

// CH82
revertStatement
    : 'REVERT' conditionNameList ';'
    ;

// CH83
signalStatement
    : 'SIGNAL' conditionName ';'
    ;

// CH17, CH82 (implicit -commalist)
conditionNameList
    : conditionName (',' conditionName)*
    ;

// CH84, CH87 (programmer-named form collapsed)
conditionName
    : computationalCondition
    | namedIoCondition
    | 'CONDITION' '(' identifier ')'
    | 'AREA'
    | 'ERROR'
    | 'FINISH'
    | 'STORAGE'
    ;

// CH85
namedIoCondition
    : ioCondition '(' reference ')'
    ;

// CH86
ioCondition
    : 'BEGINPAGE'
    | 'ENDFILE'
    | 'ENDPAGE'
    | 'KEY'
    | 'RECORD'
    | 'TRANSMIT'
    | 'UNDEFINEDFILE'
    ;

// CH88
stopStatement
    : 'STOP' ';'
    ;

// CH89
assignmentStatement
    : reference '=' expression ';'
    ;

// CH90
allocateStatement
    : 'ALLOCATE' allocation (',' allocation)* ';'
    ;

// CH91
allocation
    : identifier setOption? inOption?
    ;

// CH92, CH105 (shared SET form)
setOption
    : 'SET' '(' reference ')'
    ;

// CH93
inOption
    : 'IN' '(' reference ')'
    ;

// CH94
freeStatement
    : 'FREE' freeing (',' freeing)* ';'
    ;

// CH95
freeing
    : (reference '->')? identifier inOption?
    ;

/* CH96-153: record/stream I/O and formats. */
// CH96
openStatement
    : 'OPEN' singleOpening (',' singleOpening)* ';'
    ;

// CH97
singleOpening
    : fileOption openingOption*
    ;

// CH97, CH100-101 (opening options combined)
openingOption
    : titleOption
    | 'LINESIZE' '(' expression ')'
    | 'PAGESIZE' '(' expression ')'
    | 'STREAM'
    | 'RECORD'
    | 'INPUT'
    | 'OUTPUT'
    | 'UPDATE'
    | 'SEQUENTIAL'
    | 'DIRECT'
    | 'PRINT'
    | 'NONPRINT'
    | 'KEYED'
    | environment
    ;

// CH98
fileOption
    : 'FILE' '(' reference ')'
    ;

// CH99
titleOption
    : 'TITLE' '(' expression ')'
    ;

// CH102
closeStatement
    : 'CLOSE' singleClosing (',' singleClosing)* ';'
    ;

// CH103
singleClosing
    : fileOption environment?
    ;

// CH104
deleteStatement
    : 'DELETE' fileOption keyOption? environment? ';'
    ;

// CH106
readStatement
    : 'READ' fileOption (
        (intoOption (keyOption | keytoOption)? environment?)
        | ( setOption sizetoOption? (keyOption | keytoOption)? environment?)
    ) ';'
    ;

// CH107
intoOption
    : 'INTO' '(' reference ')'
    ;

// CH108
keyOption
    : 'KEY' '(' expression ')'
    ;

// CH109
keytoOption
    : 'KEYTO' '(' reference ')'
    ;

// CH110
rewriteStatement
    : 'REWRITE' fileOption (environment | keyOption? fromOption environment?)? ';'
    ;

// CH111
writeStatement
    : 'WRITE' fileOption fromOption keyfromOption? environment? ';'
    ;

// CH112
fromOption
    : 'FROM' '(' reference ')'
    ;

// CH113
keyfromOption
    : 'KEYFROM' '(' expression ')'
    ;

// CH114
sizetoOption
    : 'SIZETO' '(' reference ')'
    ;

// CH115-116, CH118 (GET forms combined)
getStatement
    : 'GET' (
        fileOption? skipOption? inputSpecification?
        | 'STRING' '(' expression ')' inputSpecification
    ) ';'
    ;

// CH119-120, CH122 (PUT forms combined)
putStatement
    : 'PUT' (
        fileOption? skipOption? lineOption? 'PAGE'? outputSpecification?
        | 'STRING' '(' reference ')' outputSpecification
    ) ';'
    ;

// CH117
skipOption
    : 'SKIP' ('(' expression ')')?
    ;

// CH121
lineOption
    : 'LINE' '(' expression ')'
    ;

// CH123-124, CH126 (LIST/EDIT forms combined)
inputSpecification
    : 'LIST' '(' inputTargetList ')'
    | 'EDIT' editInputPair
    ;

// CH124-125, CH127 (implicit -commalist)
inputTargetList
    : inputTarget (',' inputTarget)*
    ;

// CH125
inputTarget
    : reference
    | '(' inputTargetList 'DO' doSpec ')'
    ;

// CH127
editInputPair
    : '(' inputTargetList ')' '(' formatSpecificationList ')'
    ;

// CH128-129, CH131 (LIST/EDIT forms combined)
outputSpecification
    : 'LIST' '(' outputSourceList ')'
    | 'EDIT' editOutputPair
    ;

// CH129-130, CH132 (implicit -commalist)
outputSourceList
    : outputSource (',' outputSource)*
    ;

// CH130
outputSource
    : expression
    | '(' outputSourceList 'DO' doSpec ')'
    ;

// CH132
editOutputPair
    : '(' outputSourceList ')' '(' formatSpecificationList ')'
    ;

// CH127, CH132-134, CH153 (implicit -commalist)
formatSpecificationList
    : formatSpecification (',' formatSpecification)*
    ;

// CH133
formatSpecification
    : formatItem
    | formatIteration
    ;

// CH134-135 (combined)
formatIteration
    : (INTEGER | '(' expression ')') (formatItem | '(' formatSpecificationList ')')
    ;

// CH136-152 (format categories combined)
formatItem
    : 'F' '(' expression (',' expression)? ')'
    | 'E' '(' expression (',' expression)? ')'
    | 'P' STRING
    | 'A' ('(' expression ')')?
    | ('B' | 'B1' | 'B2' | 'B3' | 'B4') ('(' expression ')')?
    | 'L'
    | 'TAB' ('(' expression ')')?
    | 'LINE' '(' expression ')'
    | 'X' '(' expression ')'
    | 'SKIP' ('(' expression ')')?
    | 'COLUMN' '(' expression ')'
    | 'PAGE'
    | 'R' '(' identifier ')'
    ;

// CH153
formatStatement
    : 'FORMAT' '(' formatSpecificationList ')' ';'
    ;

/* CH154-200: precedence and references. CH164 makes ** right associative. */
// CH154
expression
    : expressionNine (('|:' | '!:' | '||:') expressionNine)*
    ;

// CH155
expressionNine
    : expressionEight ('&:' expressionEight)*
    ;

// CH156
expressionEight
    : expressionSeven (('|' | '!') expressionSeven)*
    ;

// CH157
expressionSeven
    : expressionSix ('&' expressionSix)*
    ;

// CH158
expressionSix
    : expressionFive (comparisonOperator expressionFive)*
    ;

// CH159
comparisonOperator
    : '>'
    | '>='
    | '='
    | '<'
    | '<='
    | '^>'
    | '^='
    | '^<'
    ;

// CH160
expressionFive
    : expressionFour ('||' expressionFour)*
    ;

// CH161
expressionFour
    : expressionThree (('+' | '-') expressionThree)*
    ;

// CH162
expressionThree
    : expressionTwo (('*' | '/') expressionTwo)*
    ;

// CH163-166 (prefix and exponentiation combined)
expressionTwo
    : (('+' | '-' | '^') expressionTwo)
    | (expressionAtom ('**' expressionTwo)?)
    ;

// CH163, CH167-168 (primitive and parenthesized forms)
expressionAtom
    : '(' expression ')'
    | reference
    | literal
    | enquiryReference
    ;

// CH167
parenthesizedExpression
    : '(' expression ')'
    ;

// CH169-170 (locator qualifier combined)
reference
    : basicReference (('->' | '.') basicReference | arguments)*
    ;

// CH172-173 (structure qualification combined)
basicReference
    : identifier (arguments? '.' identifier)*
    ;

// CH171, CH174 (subscript list combined)
arguments
    : '(' expressionList? ')'
    ;

// CH175
unsubscriptedReference
    : identifier ('.' identifier)*
    ;

// CH176-178 (constant forms combined)
literal
    : NUMBER
    | INTEGER
    | STRING
    | BITSTRING
    ;

// CH14, CH154 (implicit -commalist, used by several rules)
expressionList
    : expression (',' expression)*
    ;

// CH179-200 (enquiry variants combined)
enquiryReference
    : ('DECLARESIZE' '(:' identifier ':)')
    | ( 'NULL' '(:' ( 'POINTER' | 'OFFSET' | 'ENTRY' | 'LABEL' | 'FILE') ':)')
    | ( ('MAXVAL' | 'MINVAL' | 'EPSILON' | 'RADIX') '(:' description ':)')
    ;

/* PL/I keywords are not reserved: they may occur where an identifier is
 * expected. ANTLR's implicit literal tokens otherwise hide those names. */
// CL8-9 (low-level identifier, not a CH production)
identifier
    : ID
    | keywordAsIdentifier
    ;

// CL8-9 (parser helper for non-reserved keywords)
keywordAsIdentifier
    : 'A'
    | 'ALIGNED'
    | 'ALL'
    | 'ALLOCATE'
    | 'ANY'
    | 'AREA'
    | 'AUTOMATIC'
    | 'B'
    | 'B1'
    | 'B2'
    | 'B3'
    | 'B4'
    | 'BASED'
    | 'BEGIN'
    | 'BEGINPAGE'
    | 'BINARY'
    | 'BIT'
    | 'BUILTIN'
    | 'BY'
    | 'CALL'
    | 'CHARACTER'
    | 'CLOSE'
    | 'COLUMN'
    | 'CONDITION'
    | 'CONSTANT'
    | 'CONVERSION'
    | 'DECIMAL'
    | 'DECLARE'
    | 'DECLARESIZE'
    | 'DEFINE'
    | 'DEFINED'
    | 'DELETE'
    | 'DIMENSION'
    | 'DIRECT'
    | 'DO'
    | 'E'
    | 'EDIT'
    | 'ELSE'
    | 'END'
    | 'ENDFILE'
    | 'ENDPAGE'
    | 'ENTRY'
    | 'ENVIRONMENT'
    | 'EPSILON'
    | 'ERROR'
    | 'EXPORTS'
    | 'EXTERNAL'
    | 'F'
    | 'FILE'
    | 'FINISH'
    | 'FIXED'
    | 'FIXEDOVERFLOW'
    | 'FLOAT'
    | 'FORMAT'
    | 'FREE'
    | 'FROM'
    | 'GET'
    | 'GO'
    | 'GOTO'
    | 'IF'
    | 'IN'
    | 'INITIAL'
    | 'INPUT'
    | 'INTERNAL'
    | 'INTO'
    | 'KEY'
    | 'KEYED'
    | 'KEYFROM'
    | 'KEYTO'
    | 'L'
    | 'LABEL'
    | 'LEAVE'
    | 'LINE'
    | 'LINESIZE'
    | 'LIST'
    | 'LOOP'
    | 'MAXVAL'
    | 'MEMBER'
    | 'MINVAL'
    | 'NOCONVERSION'
    | 'NOFIXEDOVERFLOW'
    | 'NONPRINT'
    | 'NONRECURSIVE'
    | 'NONVARYING'
    | 'NOOVERFLOW'
    | 'NOSIZE'
    | 'NOUNDERFLOW'
    | 'NOZERODIVIDE'
    | 'NULL'
    | 'OFFSET'
    | 'ON'
    | 'OPEN'
    | 'OPTIONS'
    | 'OTHERWISE'
    | 'OUTPUT'
    | 'OVERFLOW'
    | 'P'
    | 'PACKAGE'
    | 'PAGE'
    | 'PAGESIZE'
    | 'PARAMETER'
    | 'PICTURE'
    | 'POINTER'
    | 'PRECISION'
    | 'PRINT'
    | 'PROCEDURE'
    | 'PUT'
    | 'R'
    | 'RADIX'
    | 'READ'
    | 'RECORD'
    | 'RECURSIVE'
    | 'REFER'
    | 'REPEAT'
    | 'RESERVED'
    | 'RETURN'
    | 'RETURNS'
    | 'REVERT'
    | 'REWRITE'
    | 'SELECT'
    | 'SEQUENTIAL'
    | 'SET'
    | 'SIGNAL'
    | 'SIZE'
    | 'SIZETO'
    | 'SKIP'
    | 'SNAP'
    | 'STATIC'
    | 'STOP'
    | 'STORAGE'
    | 'STREAM'
    | 'STRUCTURE'
    | 'SYSTEM'
    | 'TAB'
    | 'THEN'
    | 'TITLE'
    | 'TO'
    | 'TRANSMIT'
    | 'UNALIGNED'
    | 'UNDEFINEDFILE'
    | 'UNDERFLOW'
    | 'UNION'
    | 'UNTIL'
    | 'UPDATE'
    | 'VALUE'
    | 'VARIABLE'
    | 'VARYING'
    | 'WHEN'
    | 'WHILE'
    | 'WRITE'
    | 'X'
    | 'ZERODIVIDE'
    ;

/* CL1-24: low-level lexical syntax. Comments and whitespace are delimiters.
 * %INCLUDE is recognized but expansion and text-name lookup are outside the
 * context-free grammar (chapter 4 LOW-LEVEL-PARSE).
 */
INCLUDE_DIRECTIVE
    : '%INCLUDE' ~[;\r\n]* ';' -> skip
    ;

COMMENT
    : '/*' .*? '*/' -> skip
    ;

BITSTRING
    : '\'' ('\'\'' | ~'\'')* '\'' ('B' | 'B1' | 'B2' | 'B3' | 'B4')
    ;

STRING
    : '\'' ('\'\'' | ~'\'')* '\''
    ;

NUMBER
    : (DIGIT+ '.' DIGIT* | '.' DIGIT+) ('E' [+-]? DIGIT+)?
    | DIGIT+ 'E' [+-]? DIGIT+
    ;

INTEGER
    : DIGIT+
    ;

ID
    : LETTER (LETTER | DIGIT | '-')*
    ;

WS
    : [ \t\r\n\f]+ -> skip
    ;

fragment LETTER
    : [A-Z]
    ;

fragment DIGIT
    : [0-9]
    ;
