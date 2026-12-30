/*
BSD License

Grammar for the Oz programming language (as implemented by the Mozart
Programming System).

Copyright (c) 2024, The ANTLR Project. All rights reserved.

Redistribution and use in source and binary forms, with or without
modification, are permitted provided that the following conditions
are met:

1. Redistributions of source code must retain the above copyright
   notice, this list of conditions and the following disclaimer.
2. Redistributions in binary form must reproduce the above copyright
   notice, this list of conditions and the following disclaimer in the
   documentation and/or other materials provided with the distribution.
3. Neither the name of the copyright holder nor the names of its
   contributors may be used to endorse or promote products derived from
   this software without specific prior written permission.

THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS"
AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE
ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE
LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR
CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF
SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS
INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN
CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE)
ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
POSSIBILITY OF SUCH DAMAGE.
*/

lexer grammar OzLexer;

// Keywords
LOCAL     : 'local';
DECLARE   : 'declare';
IN        : 'in';
END       : 'end';
IF        : 'if';
THEN      : 'then';
ELSEIF    : 'elseif';
ELSE      : 'else';
CASE      : 'case';
OF        : 'of';
FOR       : 'for';
DO        : 'do';
THREAD    : 'thread';
PROC      : 'proc';
FUN       : 'fun';
SKIP_     : 'skip';
NOT       : 'not';
ANDTHEN   : 'andthen';
ORELSE    : 'orelse';
TRUE_     : 'true';
FALSE_    : 'false';
UNIT      : 'unit';
RETURN    : 'return';

// Punctuation / operators
LBRACE    : '{';
RBRACE    : '}';
LPAREN    : '(';
RPAREN    : ')';
LBRACKET  : '[';
RBRACKET  : ']';
BOX       : '[]';
PIPE      : '|';
COLON     : ':';
DOTDOT    : '..';
DOT       : '.';
HASH      : '#';
COMMA     : ',';
EQ        : '=';
EQEQ      : '==';
NEQ       : '\\=';
LE        : '=<';
GE        : '>=';
LT        : '<';
GT        : '>';
PLUS      : '+';
MINUS     : '-';
STAR      : '*';
SLASH     : '/';
AT        : '@';
LARROW    : '<-';
DOLLAR    : '$';
UNDERSCORE: '_';

fragment DIGIT  : [0-9];
fragment UPPER  : [A-Z];
fragment LOWER  : [a-z];
fragment ALNUM  : [a-zA-Z0-9_];

FLOAT : DIGIT+ '.' DIGIT+ ([eE] [+-]? DIGIT+)?;
INT   : DIGIT+;

VARIABLE : (UPPER | '_') ALNUM*;
ATOM     : LOWER ALNUM*
         | '\'' (ESC | ~['\\])* '\''
         ;

STRING : '"' (ESC | ~["\\])* '"';

fragment ESC : '\\' .;

LINE_COMMENT  : '%' ~[\r\n]* -> skip;
BLOCK_COMMENT : '/*' .*? '*/' -> skip;

WS : [ \t\r\n]+ -> skip;
