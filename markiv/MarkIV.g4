/*
BSD License
Copyright (c) 2026, Mark IV / VISION:Builder grammar contributors.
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

// Mark IV / VISION:Builder "card deck" grammar.
//
// Mark IV (1967, Informatics Inc.) described files via fixed-column "cards"
// (80-column punched-card-style records): an FD statement defines a file,
// D1/D2 statements describe each field, Ln statements supply column
// headings, and LR/ER/PR/En statements define relationships, processing
// selection, and report output. See README.md for the important caveat
// about which product generation this grammar's column layouts were
// actually verified against, and for the lenient-lexing simplification
// documented there (this grammar tokenizes whitespace-delimited fields
// rather than enforcing exact 1-based column positions).
grammar MarkIV;

// Entry rule: one or more statement cards (or blank lines), end of file.
markivFile
    : line* EOF
    ;

line
    : statement EOL
    | EOL
    ;

statement
    : fdStatement
    | d1Statement
    | d2Statement
    | lnStatement
    | lrStatement
    | erStatement
    | prStatement
    | enStatement
    | genericStatement
    ;

// FD - File Definition.
fdStatement
    : name=field FD field*
    ;

// D1 - File Definition, field description (first half).
d1Statement
    : name=field D1STMT field*
    ;

// D2 - File Definition, field description (second half).
d2Statement
    : name=field D2STMT field*
    ;

// Ln - File Definition, column-heading text for a field (L1-L9).
lnStatement
    : name=field LSTMT field*
    ;

// LR - Logical Relationship Definition.
lrStatement
    : name=field LR field*
    ;

// ER - Processing and Record Selection header.
erStatement
    : name=field ER field*
    ;

// PR - Processing and Record Selection body.
prStatement
    : name=field PR field*
    ;

// En - Output Specification (E1-E9).
enStatement
    : name=field ESTMT field*
    ;

// Fallback for every other two-character statement code this grammar does
// not model explicitly (AA, AD, BA, Bn, BX, BY, BZ, TE, Fn, Kn, Rn, Pn, Tn,
// Wn, and others listed in the Specifications Guide's "Fixed Format
// Statement Listing" chapter). Accepted leniently as name + code + fields
// so a full card deck using statement types outside this grammar's modeled
// subset still parses instead of failing outright.
genericStatement
    : name=field code=field field*
    ;

field
    : NAME
    | NUM
    | TEXT
    | FIELD
    ;

// Lexer rules for the statement-type keywords this grammar models
// explicitly. These must be declared before the generic NAME/FIELD rules
// below so ANTLR's first-rule-wins tie-break prefers the keyword over a
// same-length generic identifier/field match.
FD      : 'FD' ;
D1STMT  : 'D1' ;
D2STMT  : 'D2' ;
LR      : 'LR' ;
ER      : 'ER' ;
PR      : 'PR' ;
LSTMT   : 'L' [1-9] ;
ESTMT   : 'E' [1-9] ;

NAME
    : [A-Za-z#] [A-Za-z0-9#\-]*
    ;

NUM
    : [0-9]+ ( '.' [0-9]+ )?
    ;

// Quoted free text, used for fields whose real fixed-column content may
// contain embedded spaces (column headings, descriptions, requestor name).
TEXT
    : '"' ( ~["\r\n] )* '"'
    ;

// Catch-all for any other whitespace-delimited field content (single-letter
// flags, GDBI option codes, branch-field references, etc.) not already
// matched by a more specific token above.
FIELD
    : ~[ \t\r\n]+
    ;

WS
    : [ \t]+ -> skip
    ;

EOL
    : [\r\n]+
    ;
