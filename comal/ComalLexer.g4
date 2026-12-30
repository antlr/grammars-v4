/*
 * COMAL-80 (Common Algorithmic Language)
 *   Borge R. Christensen & Benedict Lofstedt, 1973 (Danish original);
 *   COMAL-80 is the widely implemented, standardized dialect (the "Common
 *   Core" agreed by European COMAL implementers circa 1980).
 *
 * This grammar targets COMAL-80's structured control flow: PROC/ENDPROC,
 * FUNC/ENDFUNC, WHILE/ENDWHILE, REPEAT/UNTIL, IF/THEN/ELSE/ENDIF,
 * FOR/NEXT, CASE/WHEN/OTHERWISE/ENDCASE.
 *
 * Copyright (c) 2026
 * SPDX-License-Identifier: MIT
 */

lexer grammar ComalLexer;

options {
    caseInsensitive = true;
}

LINE_COMMENT: ('//' | 'REM') ~[\r\n]* -> skip;

PROC: 'PROC';
ENDPROC: 'ENDPROC';
FUNC: 'FUNC';
ENDFUNC: 'ENDFUNC';
CLOSED: 'CLOSED';
LOCAL: 'LOCAL';
REF: 'REF';
RETURN: 'RETURN';
WHILE: 'WHILE';
ENDWHILE: 'ENDWHILE';
REPEAT: 'REPEAT';
UNTIL: 'UNTIL';
FOR: 'FOR';
TO: 'TO';
STEP: 'STEP';
NEXT: 'NEXT';
DO: 'DO';
IF: 'IF';
THEN: 'THEN';
ELSE: 'ELSE';
ELIF: 'ELIF';
ENDIF: 'ENDIF';
CASE: 'CASE';
OF: 'OF';
WHEN: 'WHEN';
OTHERWISE: 'OTHERWISE';
ENDCASE: 'ENDCASE';
PRINT: 'PRINT';
INPUT: 'INPUT';
DIM: 'DIM';
AND: 'AND';
OR: 'OR';
NOT: 'NOT';
MOD: 'MOD';
DIV: 'DIV';
TRUE_: 'TRUE';
FALSE_: 'FALSE';
EXIT: 'EXIT';
STOP: 'STOP';

ASSIGN: ':=';
EQ: '=';
NEQ: '<>';
LE: '<=';
GE: '>=';
LT: '<';
GT: '>';
PLUS: '+';
MINUS: '-';
STAR: '*';
SLASH: '/';
CARET: '^';
LPAREN: '(';
RPAREN: ')';
COMMA: ',';
SEMI: ';';
AMPERSAND: '&';

fragment DIGIT: [0-9];
NUMBER: DIGIT+ ('.' DIGIT+)?;

STRING: '"' (~["\r\n])* '"';

IDENT: [A-Z][A-Z0-9_]* [$%]?;

NEWLINE: '\r'? '\n';
WS: [ \t]+ -> skip;
