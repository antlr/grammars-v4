/*
BSD License

Copyright (c) 2026, Tom Everett
All rights reserved.

Redistribution and use in source and binary forms, with or without
modification, are permitted provided that the following conditions are met:

1. Redistributions of source code must retain the above copyright notice, this
   list of conditions and the following disclaimer.
2. Redistributions in binary form must reproduce the above copyright notice,
   this list of conditions and the following disclaimer in the documentation
   and/or other materials provided with the distribution.

THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS" AND
ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED
WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE
FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL
DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR
SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY,
OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
*/

// Grammar for Wavefront OBJ 3D geometry files.
grammar OBJ;

objFile
    : statement* EOF
    ;

statement
    : vertexStatement
    | textureVertexStatement
    | normalVertexStatement
    | parameterVertexStatement
    | faceStatement
    | lineStatement
    | pointStatement
    | groupStatement
    | objectStatement
    | smoothingStatement
    | materialLibStatement
    | useMaterialStatement
    ;

vertexStatement
    : 'v' number number number number?
    ;

textureVertexStatement
    : 'vt' number number? number?
    ;

normalVertexStatement
    : 'vn' number number number
    ;

parameterVertexStatement
    : 'vp' number number? number?
    ;

faceStatement
    : 'f' faceVertex faceVertex faceVertex+
    ;

faceVertex
    : INT ('/' INT? ('/' INT)?)?
    ;

lineStatement
    : 'l' INT INT+
    ;

pointStatement
    : 'p' INT+
    ;

groupStatement
    : 'g' name+
    ;

objectStatement
    : 'o' name
    ;

smoothingStatement
    : 's' (INT | OFF)
    ;

materialLibStatement
    : 'mtllib' name+
    ;

useMaterialStatement
    : 'usemtl' name
    ;

name
    : NAME
    ;

number
    : FLOAT
    | INT
    ;

OFF
    : 'off'
    ;

FLOAT
    : SIGN? DIGIT* '.' DIGIT+ EXPONENT?
    | SIGN? DIGIT+ '.' DIGIT* EXPONENT?
    | SIGN? DIGIT+ EXPONENT
    ;

INT
    : SIGN? DIGIT+
    ;

NAME
    : NAME_CHAR+
    ;

fragment EXPONENT
    : [eE] SIGN? DIGIT+
    ;

fragment SIGN
    : [+-]
    ;

fragment DIGIT
    : [0-9]
    ;

fragment NAME_CHAR
    : ~[ \t\r\n#/]
    ;

COMMENT
    : '#' ~[\r\n]* -> skip
    ;

LINE_CONTINUATION
    : '\\' '\r'? '\n' -> skip
    ;

NEWLINE
    : ('\r'? '\n')+ -> skip
    ;

WS
    : [ \t]+ -> skip
    ;
