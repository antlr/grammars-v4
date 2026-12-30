// OPL (Organiser Programming Language) lexer.
//
// Targets the Psion Series 3/3a OPL dialect, documented in "PSION Programming
// Reference" (see opl/README.md and opl/docs/ for the sources this grammar was
// checked against). Keywords are case-insensitive, matching the manual's note
// that "you can use upper or lower case letters when entering OPL keywords."
//
// One extension beyond the verified Series 3/3a and EPOC32 references is
// included: a FOR/TO/STEP/NEXT loop (see README.md "Notes" — the real OPL
// dialects documented here have no FOR/NEXT loop; NEXT is only a data-file
// command in those references).

lexer grammar OplLexer;

options {
    caseInsensitive = true;
}

// Keywords
PROC: 'PROC';
ENDP: 'ENDP';
LOCAL: 'LOCAL';
GLOBAL: 'GLOBAL';
IF: 'IF';
ELSEIF: 'ELSEIF';
ELSE: 'ELSE';
ENDIF: 'ENDIF';
WHILE: 'WHILE';
ENDWH: 'ENDWH';
DO: 'DO';
UNTIL: 'UNTIL';
FOR: 'FOR';
TO: 'TO';
STEP: 'STEP';
NEXT: 'NEXT';
GOTO: 'GOTO';
RETURN: 'RETURN';
BREAK: 'BREAK';
CONTINUE: 'CONTINUE';
STOP: 'STOP';
PRINT: 'PRINT';
INPUT: 'INPUT';
VECTOR: 'VECTOR';
ENDV: 'ENDV';
AT: 'AT';
PAUSE: 'PAUSE';
CLS: 'CLS';
AND: 'AND';
OR: 'OR';
NOT: 'NOT';

// GET$/KEY$ must be matched before GET/KEY, and both before the generic NAME rule.
GETSTR: 'GET$';
KEYSTR: 'KEY$';
GET: 'GET';
KEY: 'KEY';

// REM ... — the rest of the line is a comment (§2.4/§2.6 of the reference).
REM: 'REM' ~[\r\n]* -> channel(HIDDEN);

DCOLON: '::';
COLON: ':';
COMMA: ',';
SEMI: ';';
LPAREN: '(';
RPAREN: ')';
POW: '**';
PLUS: '+';
MINUS: '-';
STAR: '*';
SLASH: '/';
PERCENT: '%';
NE: '<>';
LE: '<=';
GE: '>=';
EQ: '=';
LT: '<';
GT: '>';

// Hexadecimal long-integer constant, e.g. &C8 (see Appendix / HEX$ entry).
HEXLIT: '&' [0-9A-F]+;

FLOAT:
    DIGITS '.' DIGITS? EXPONENT?
    | '.' DIGITS EXPONENT?
    | DIGITS EXPONENT
;
fragment EXPONENT: 'E' [+-]? DIGITS;
fragment DIGITS: [0-9]+;

INT: [0-9]+;

// A doubled quote inside a string represents one literal quote character.
STRING: '"' ('""' | ~'"')* '"';

// Variable/procedure names: up to 8 characters, start with a letter, optional
// type suffix (% integer, & long integer, $ string; no suffix = floating point).
NAME: LETTER (LETTER | [0-9])* ('%' | '&' | '$')?;
fragment LETTER: [A-Z];

NL: '\r\n' | '\r' | '\n';
WS: [ \t]+ -> channel(HIDDEN);
ERROR_CHAR: .;
