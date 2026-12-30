/*
BSD License

Copyright (c) 2024, the grammars-v4 contributors
All rights reserved.

Redistribution and use in source and binary forms, with or without
modification, are permitted provided that the following conditions are met:

1. Redistributions of source code must retain the above copyright notice,
   this list of conditions and the following disclaimer.
2. Redistributions in binary form must reproduce the above copyright notice,
   this list of conditions and the following disclaimer in the documentation
   and/or other materials provided with the distribution.
3. Neither the name of the copyright holder nor the names of its
   contributors may be used to endorse or promote products derived from this
   software without specific prior written permission.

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

// A lexer for the sed (stream editor) scripting language: POSIX sed plus a
// number of common GNU sed extensions (addr1,+N / addr1,~N / first~step
// addresses, the T and Q commands, the e command, and the I/M address
// regex flags). The substitute/transliterate delimiter is fixed to '/',
// which covers the overwhelming majority of real-world scripts; sed's
// "any character may be a delimiter" feature is a documented limitation,
// see README.md.

lexer grammar sedLexer;

tokens { SLASH, TEXT, WFILE, FLAGCHAR, LABEL_TEXT, FILENAME_TEXT, INS_TEXT }

// A backslash escaping a line terminator must consume the whole terminator
// (`\r\n` or `\n`), not just one character of it -- otherwise an escaped
// CRLF (as produced by a Windows/CRLF checkout of `a\`/`i\`/`c\` text) only
// swallows the `\r`, leaving a bare `\n` that ends TM_TEXT early and drops
// the following text line into the wrong lexer mode.
fragment ESC: '\\' ('\r'? '\n' | .) ;
fragment NL: '\r'? '\n' ;

// ---- default mode -------------------------------------------------------

WS: [ \t]+ -> skip ;
COMMENT: '#' ~[\r\n]* -> skip ;
NEWLINE: NL ;
SEMI: ';' ;
DOLLAR: '$' ;
NOT: '!' ;
LBRACE: '{' ;
RBRACE: '}' ;
COMMA: ',' ;
TILDE: '~' ;
PLUS: '+' ;
NUMBER: [0-9]+ ;

ADDR_REGEX: '/' (ESC | ~[/\\\r\n])* '/' [IM]* ;

S_CMD: 's' -> pushMode(SUBST_AFTER_S) ;
Y_CMD: 'y' -> pushMode(TRANS_AFTER_Y) ;

COLON_CMD: ':' -> pushMode(LABEL_MODE) ;
B_CMD: 'b' -> pushMode(LABEL_MODE) ;
T_CMD: 't' -> pushMode(LABEL_MODE) ;
TT_CMD: 'T' -> pushMode(LABEL_MODE) ;

R_CMD: 'r' -> pushMode(FILENAME_MODE) ;
W_CMD: 'w' -> pushMode(FILENAME_MODE) ;
RR_CMD: 'R' -> pushMode(FILENAME_MODE) ;
WW_CMD: 'W' -> pushMode(FILENAME_MODE) ;
E_CMD: 'e' -> pushMode(FILENAME_MODE) ;

A_CMD: 'a' -> pushMode(TEXT_MODE) ;
I_CMD: 'i' -> pushMode(TEXT_MODE) ;
C_CMD: 'c' -> pushMode(TEXT_MODE) ;

P_CMD: 'p' ;
PP_CMD: 'P' ;
D_CMD: 'd' ;
DD_CMD: 'D' ;
G_CMD: 'g' ;
GG_CMD: 'G' ;
H_CMD: 'h' ;
HH_CMD: 'H' ;
X_CMD: 'x' ;
N_CMD: 'n' ;
NN_CMD: 'N' ;
Q_CMD: 'q' ;
QQ_CMD: 'Q' ;
EQ_CMD: '=' ;
L_CMD: 'l' ;
Z_CMD: 'z' ;
FF_CMD: 'F' ;

// ---- s/regex/replacement/flags ------------------------------------------

mode SUBST_AFTER_S;
AS_SLASH: '/' -> type(SLASH), mode(SUBST_REGEX) ;

mode SUBST_REGEX;
SR_TEXT: (ESC | ~[/\\\r\n])+ -> type(TEXT) ;
SR_SLASH: '/' -> type(SLASH), mode(SUBST_REPL) ;

mode SUBST_REPL;
SP_TEXT: (ESC | ~[/\\\r\n])+ -> type(TEXT) ;
SP_SLASH: '/' -> type(SLASH), mode(SUBST_FLAGS) ;

mode SUBST_FLAGS;
SF_WS: [ \t]+ -> skip ;
SF_WFILE: 'w' [ \t]+ ~[\r\n]+ -> type(WFILE), popMode ;
SF_FLAGCHAR: [a-zA-Z0-9] -> type(FLAGCHAR) ;
SF_NEWLINE: NL -> type(NEWLINE), popMode ;
SF_SEMI: ';' -> type(SEMI), popMode ;
SF_RBRACE: '}' -> type(RBRACE), popMode ;

// ---- y/src/dst/ -----------------------------------------------------------

mode TRANS_AFTER_Y;
AY_SLASH: '/' -> type(SLASH), mode(TRANS_SRC) ;

mode TRANS_SRC;
TS_TEXT: (ESC | ~[/\\\r\n])+ -> type(TEXT) ;
TS_SLASH: '/' -> type(SLASH), mode(TRANS_DST) ;

mode TRANS_DST;
TD_TEXT: (ESC | ~[/\\\r\n])+ -> type(TEXT) ;
TD_SLASH: '/' -> type(SLASH), popMode ;

// ---- labels: ':' label, 'b' label, 't' label, 'T' label -------------------

mode LABEL_MODE;
LM_WS: [ \t]+ -> skip ;
LM_TEXT: ~[ \t\r\n;}]+ -> type(LABEL_TEXT), popMode ;
LM_NEWLINE: NL -> type(NEWLINE), popMode ;
LM_SEMI: ';' -> type(SEMI), popMode ;
LM_RBRACE: '}' -> type(RBRACE), popMode ;

// ---- filenames/shell commands: 'r','w','R','W','e' file -------------------

mode FILENAME_MODE;
FM_WS: [ \t]+ -> skip ;
FM_TEXT: ~[\r\n]+ -> type(FILENAME_TEXT), popMode ;
FM_NEWLINE: NL -> type(NEWLINE), popMode ;

// ---- inserted text: 'a','i','c' text ---------------------------------------

mode TEXT_MODE;
TM_TEXT: ( ESC | ~[\\\r\n] )* NL? -> type(INS_TEXT), popMode ;
