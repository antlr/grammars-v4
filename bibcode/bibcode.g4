/*
BSD License

Copyright (c) 2020, Tom Everett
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

// https://web.archive.org/web/20110607153038/http://cdsweb.u-strasbg.fr/simbad/refcode/refcode-paper.html

// $antlr-format alignTrailingComments true, columnLimit 150, minEmptyLines 1, maxEmptyLinesToKeep 1, reflowComments false, useTab false
// $antlr-format allowShortRulesOnASingleLine false, allowShortBlocksOnASingleLine true, alignSemicolons hanging, alignColons hanging

grammar bibcode;

bibcode
    : year publish volume pagesection author EOF
    ;

year
    : DIGIT DIGIT DIGIT DIGIT
    ;

publish
    : (letter | digit | DOT | AMP) (letter | digit | DOT | AMP) (letter | digit | DOT | AMP) (
        letter
        | digit
        | DOT
        | AMP
    ) (letter | digit | DOT | AMP)
    ;

volume
    : (letter | digit | DOT) (letter | digit | DOT) (letter | digit | DOT) (letter | digit | DOT)
    ;

pagesection
    : section? page
    ;

section
    : letter
    ;

page
    : (digit | DOT)+
    ;

author
    : letter
    ;

DOT
    : '.'
    ;

AMP
    : '&'
    ;

letter
    : UPPERLETTER
    | LOWERLETTER
    ;

digit
    : DIGIT
    ;

UPPERLETTER
    : [A-Z]
    ;

LOWERLETTER
    : [a-z]
    ;

DIGIT
    : [0-9]
    ;

WS
    : [ \r\n\t]+ -> skip
    ;