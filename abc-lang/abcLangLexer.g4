/*
BSD License
Copyright (c) 2026, Tom Everett
All rights reserved.
Redistribution and use in source and binary forms, with or without
modification, are permitted provided that the following conditions
are met:
1. Redistributions of source code must retain the above copyright
   notice, this list of conditions and the following disclaimer.
2. Redistributions in binary form must reproduce the above copyright
   notice, this list of conditions and the following disclaimer in the
   documentation and/or other materials provided with the distribution.
3. Neither the name of Tom Everett nor the names of its contributors
   may be used to endorse or promote products derived from this software
   without specific prior written permission.
THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
"AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR
A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT
HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT
LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
(INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
*/

// A grammar for ABC, the 1987 CWI Amsterdam teaching/programming language
// that was the direct predecessor of, and a major syntactic influence on,
// Python (indentation-delimited blocks, HOW TO / procedures, etc).
//
// Indentation handling (INDENT/DEDENT synthesized by a lexer base class)
// follows the same pattern used by python/python3/Python3Lexer.g4 in this
// repository, adapted to ABC's simpler layout rules.
//
// Reference: The ABC Programmer's Handbook, L. Geurts, L. Meertens, S. Pemberton.
// https://homepages.cwi.nl/~steven/abc/programmers/handbook.html

lexer grammar abcLangLexer;

options {
    superClass = abcLangLexerBase;
}

tokens {
    INDENT,
    DEDENT
}

// ---- multi-word keyword ----
HOWTO: 'HOW' SPACES 'TO';

// ---- keywords (case as conventionally written in the handbook) ----
PUT     : 'PUT';
IN      : 'IN';
IF      : 'IF';
SELECT  : 'SELECT';
ELSE    : 'ELSE';
WHILE   : 'WHILE';
FOR     : 'FOR';
WRITE   : 'WRITE';
READ    : 'READ';
EG      : 'EG';
RAW     : 'RAW';
SET     : 'SET';
RANDOM  : 'RANDOM';
REMOVE  : 'REMOVE';
FROM    : 'FROM';
INSERT  : 'INSERT';
DELETE  : 'DELETE';
PASS    : 'PASS';
CHECK   : 'CHECK';
QUIT    : 'QUIT';
RETURN  : 'RETURN';
REPORT  : 'REPORT';
SUCCEED : 'SUCCEED';
FAIL    : 'FAIL';
AND     : 'AND';
OR      : 'OR';
NOT     : 'NOT';
SOME    : 'SOME';
EACH    : 'EACH';
NO      : 'NO';
HAS     : 'HAS';
KEYS    : 'keys';
MOD     : 'mod';

// lowercase operator words (distinct from the IN keyword above)
NOT_MEMBER: 'not.in';
MEMBER    : 'in';

// ---- symbols ----
RANGE      : '..';
POWER      : '**';
REPEAT_OP  : '^^';
COLON      : ':';
COMMA      : ',';
SEMI       : ';';
SLASH      : '/';
STAR       : '*';
PLUS       : '+';
MINUS      : '-';
JOIN_OP    : '^';
LE         : '<=';
GE         : '>=';
NE         : '<>';
LT         : '<';
GT         : '>';
EQ         : '=';
LBRACK     : '[' {this.openBrace();};
RBRACK     : ']' {this.closeBrace();};
LBRACE     : '{' {this.openBrace();};
RBRACE     : '}' {this.closeBrace();};
LPAREN     : '(' {this.openBrace();};
RPAREN     : ')' {this.closeBrace();};
HASH       : '#';
TILDE      : '~';
AT         : '@';
PIPE       : '|';

NEWLINE: ({this.atStartOfInput()}? SPACES | ( '\r'? '\n' | '\r') SPACES?) {this.onNewLine();};

NUMBER: DIGIT+ ('.' DIGIT+)? (('e' | 'E') [+-]? DIGIT+)?;

TEXT: '\'' ( '\'\'' | ~['\r\n])* '\'' | '"' ( '""' | ~["\r\n])* '"';

NAME: ID_START ID_CONTINUE* ('.' ID_START ID_CONTINUE*)*;

COMMENT: '\\' ~[\r\n]* -> skip;

WS: [ \t]+ -> skip;

fragment SPACES: [ \t]+;
fragment DIGIT: [0-9];
fragment ID_START: [A-Za-z_];
fragment ID_CONTINUE: [A-Za-z0-9_];

UNKNOWN_CHAR: .;
