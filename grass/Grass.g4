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

// A grammar for GRASS (GRAphics Symbiosis System), Tom DeFanti's 1970s
// interactive scripting language for real-time 2D/3D vector-graphics
// animation (PDP-11/45 + Vector General display), as described in
// DeFanti, "The Digital Component of the Circle Graphics Habitat",
// 1976 National Computer Conference proceedings (see docs/cgh-defanti-1976.pdf).
//
// This grammar covers the documented-subset syntax: the two general command
// forms (COMMANDNAME ARG,ARG,... and VARIABLE=EXPRESSION), named and unnamed
// macros, DO/CALL macro invocation, IF/SKIP control flow, ONERROR trapping,
// DOLOOP parallel macro execution, PROMPT/INPUT, string-variable macro
// execution, and the fixed, prenamed variable classes (local/global
// fixed/floating/string/array variables and the analog dial/slider/
// joystick/tablet/function-switch/output device variables). See README.md
// Notes for deliberate scope decisions where the surviving paper does not
// give exact per-command argument syntax (that detail lived only in the
// system's on-line HELP file, which is lost).

grammar Grass;

// ---------------------------------------------------------------------------
// Parser rules
// ---------------------------------------------------------------------------

program
    : sep? (statement (sep statement)*)? sep? EOF
    ;

sep
    : (SEMI | EOL)+
    ;

statementList
    : sep? (statement (sep statement)*)? sep?
    ;

statement
    : macroDef
    | labelDef
    | unnamedMacro
    | ifStatement
    | skipStatement
    | onerrorStatement
    | doloopStatement
    | promptStatement
    | inputStatement
    | doStatement
    | callStatement
    | assignment
    | command
    | variable
    ;

macroDef
    : NAME COLON unnamedMacro
    ;

labelDef
    : NAME COLON
    ;

unnamedMacro
    : LANGLE statementList RANGLE
    ;

ifStatement
    : IF variable relop expr COMMA statement
    ;

relop
    : EQUALS
    | GT
    | LT
    | EQ
    | NE
    ;

skipStatement
    : SKIP_KW skipTarget
    ;

skipTarget
    : MINUS? NUMBER
    | NAME
    ;

onerrorStatement
    : ONERROR variable COMMA statement
    ;

doloopStatement
    : DOLOOP doloopArg (COMMA doloopArg)*
    ;

doloopArg
    : commandName
    | unnamedMacro
    ;

promptStatement
    : PROMPT expr (COMMA expr)*
    ;

inputStatement
    : INPUT variable
    ;

doStatement
    : DO commandName (COMMA argList)?
    ;

callStatement
    : CALL commandName (COMMA argList)?
    ;

assignment
    : variable EQUALS expr
    ;

command
    : commandName argList?
    ;

commandName
    : NAME (SLASH (NAME | SINGLEVAR))?
    ;

argList
    : expr (COMMA expr)*
    ;

expr
    : LPAREN expr RPAREN                      # parenExpr
    | functionCall                            # functionCallExpr
    | MINUS expr                              # unaryMinusExpr
    | expr op=(STAR | SLASH) expr             # mulDivExpr
    | expr op=(PLUS | MINUS) expr             # addSubExpr
    | variable                                # variableExpr
    | NUMBER                                  # numberExpr
    | string                                  # stringExpr
    | NAME                                    # nameExpr
    ;

functionCall
    : NAME LPAREN argList? RPAREN
    ;

string
    : SQSTRING
    | DQSTRING
    ;

variable
    : DOLLARVAR
    | LOCALFIXEDVAR
    | LOCALFLOATVAR
    | GLOBALFIXEDVAR
    | GLOBALFLOATVAR
    | ARRAYVAR
    | DIALVAR
    | SLIDEVAR
    | JOYVAR
    | PDIALVAR
    | TABVAR
    | FSVAR
    | ANALOGOUT
    | SINGLEVAR
    ;

// ---------------------------------------------------------------------------
// Lexer rules
// ---------------------------------------------------------------------------

// Keywords and relational-operator words are reserved globally (not only in
// the statement positions where the paper shows them), even though this
// shadows a same-spelled variable/picture name — a deliberate scope decision
// documented in README.md.

DO      : 'DO';
CALL    : 'CALL';
SKIP_KW : 'SKIP';
IF      : 'IF';
ONERROR : 'ONERROR';
DOLOOP  : 'DOLOOP';
PROMPT  : 'PROMPT';
INPUT   : 'INPUT';
GT      : 'GT';
LT      : 'LT';
EQ      : 'EQ';
NE      : 'NE';

// String variables: $A - $Z
DOLLARVAR : '$' [A-Z];

// Local macro variables: LA-LZ (fixed), EA-EZ (floating)
LOCALFIXEDVAR : 'L' [A-Z];
LOCALFLOATVAR : 'E' [A-Z];

// Global variables: VA-VZ, WA-WZ (fixed), FA-FZ (floating)
GLOBALFIXEDVAR : [VW] [A-Z];
GLOBALFLOATVAR : 'F' [A-Z];

// Global fixed-and-floating arrays: AA-AZ
ARRAYVAR : 'A' [A-Z];

// Function switches: FS0-FS15 (checked before GLOBALFLOATVAR / NAME by
// maximal munch since it's the longer match on this input)
FSVAR : 'FS' [0-9] [0-9]?;

// Analog dials/sliders/extra dials: D0-D9, S0-S9, P0-P3
DIALVAR  : 'D' [0-9];
SLIDEVAR : 'S' [0-9];
PDIALVAR : 'P' [0-3];

// Joysticks: JX,JY,JZ,KX,KY,KZ
JOYVAR : [JK] [XYZ];

// Tablet: TX,TY,TZ
TABVAR : 'T' [XYZ];

// Analog outputs: OA-OH
ANALOGOUT : 'O' [A-H];

// Global single-letter fixed variables: A-Z
SINGLEVAR : [A-Z];

NUMBER : [0-9]+ ('.' [0-9]+)?;

// Picture/macro/command names and function names: any alphanumeric run
// containing at least one character, e.g. GLOBE, BFLY1, 3DAXES, SQR, ATN.
// Declared after the fixed-form variable/keyword rules above so maximal
// munch and rule order let those win their ties; this rule is the generic
// fallback for everything else.
NAME : [A-Z0-9]+;

SQSTRING : '\'' ~[']* '\'';
DQSTRING : '"' ~["]* '"';

SEMI   : ';';
COLON  : ':';
COMMA  : ',';
EQUALS : '=';
PLUS   : '+';
MINUS  : '-';
STAR   : '*';
SLASH  : '/';
LPAREN : '(';
RPAREN : ')';
LANGLE : '<';
RANGLE : '>';

EOL : [\r\n]+;

WS : [ \t]+ -> skip;
