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

/*
 * A grammar for the ISO 10303-21 "clear text encoding of the exchange
 * structure" -- the physical file format used by STEP (.step / .stp) files.
 *
 * https://www.iso.org/standard/63141.html
 */

grammar step;

exchangeFile
    : ISO_10303_21 SEMI headerSection section* END_ISO_10303_21 SEMI EOF
    ;

headerSection
    : HEADER SEMI record+ ENDSEC SEMI
    ;

section
    : dataSection
    | anchorSection
    | referenceSection
    | signatureSection
    ;

dataSection
    : DATA (LPAREN parameterList? RPAREN)? SEMI entityInstance* ENDSEC SEMI
    ;

anchorSection
    : ANCHOR SEMI entityInstance* ENDSEC SEMI
    ;

referenceSection
    : REFERENCE SEMI entityInstance* ENDSEC SEMI
    ;

signatureSection
    : SIGNATURE SEMI record* ENDSEC SEMI
    ;

record
    : keyword LPAREN parameterList? RPAREN SEMI
    ;

entityInstance
    : entityInstanceName EQUAL (simpleRecord | subsuperRecord) SEMI
    ;

simpleRecord
    : keyword LPAREN parameterList? RPAREN
    ;

subsuperRecord
    : LPAREN simpleRecord+ RPAREN
    ;

parameterList
    : parameter (COMMA parameter)*
    ;

parameter
    : NODEFINED
    | OMITTED
    | INTEGER
    | REAL
    | STRING
    | BINARY
    | ENUMERATION
    | entityInstanceName
    | LPAREN parameterList? RPAREN
    | typedParameter
    ;

typedParameter
    : keyword LPAREN parameter RPAREN
    ;

entityInstanceName
    : HASH INTEGER
    ;

keyword
    : KEYWORD
    ;

// section keywords

ISO_10303_21
    : 'ISO-10303-21'
    ;

END_ISO_10303_21
    : 'END-ISO-10303-21'
    ;

HEADER
    : 'HEADER'
    ;

ENDSEC
    : 'ENDSEC'
    ;

DATA
    : 'DATA'
    ;

ANCHOR
    : 'ANCHOR'
    ;

REFERENCE
    : 'REFERENCE'
    ;

SIGNATURE
    : 'SIGNATURE'
    ;

// punctuation

HASH
    : '#'
    ;

EQUAL
    : '='
    ;

SEMI
    : ';'
    ;

COMMA
    : ','
    ;

LPAREN
    : '('
    ;

RPAREN
    : ')'
    ;

NODEFINED
    : '$'
    ;

OMITTED
    : '*'
    ;

// literals

REAL
    : SIGN? DIGIT+ '.' DIGIT* EXPONENT?
    ;

INTEGER
    : SIGN? DIGIT+
    ;

STRING
    : '\'' ('\'\'' | ~['\r\n])* '\''
    ;

BINARY
    : '"' [0-3] HEXDIGIT* '"'
    ;

ENUMERATION
    : '.' [A-Za-z_] [A-Za-z0-9_]* '.'
    ;

// a "keyword" is any EXPRESS entity-type / defined-type name; user-defined
// (as opposed to declared-in-schema) keywords may carry a leading '!'
KEYWORD
    : '!'? [A-Za-z_] [A-Za-z0-9_]*
    ;

fragment SIGN
    : [+\-]
    ;

fragment DIGIT
    : [0-9]
    ;

fragment HEXDIGIT
    : [0-9A-Fa-f]
    ;

fragment EXPONENT
    : [eE] SIGN? DIGIT+
    ;

// ISO 10303-21 remarks: "/* ... */", may appear anywhere white space may appear
COMMENT
    : '/*' .*? '*/' -> skip
    ;

WS
    : [ \t\r\n]+ -> skip
    ;
