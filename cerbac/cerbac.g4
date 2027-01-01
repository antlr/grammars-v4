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

grammar cerbac;

policy
    : 'PolicyStatement' ':' policylist EOF
    ;

policylist
    : '[' policystatement (',' policystatement)* ']'
    ;

policystatement
    : '{' decllist '}'
    ;

decllist
    : decl (',' decl)*
    ;

decl
    : iddecl
    | typedecl
    | actiondecl
    | whatdecl
    | whodecl
    | triggerdecl
    | whydecl
    | howdecl
    | whendecl
    | wheredecl
    ;

iddecl
    : '"Id"' ':' QUOTEDSTRING
    ;

typedecl
    : '"Type"' ':'  ('"A+"'| '"A-"'| '"O+"'| '"O-"')
    ;

whodecl
    : '"Who"' ':'  ('*' | QUOTEDSTRING)
    ;

actiondecl
    : '"Action"' ':' ('*' | stringlist)
    ;

whatdecl
    : '"What"' ':' kvlist
    ;

triggerdecl
    : '"Trigger"' ':' QUOTEDSTRING
    ;

whydecl
    : '"Why"' ':' QUOTEDSTRING
    ;

howdecl
    : '"How"' ':' QUOTEDSTRING
    ;

wheredecl
    : '"Where"' ':' kvlist
    ;

whendecl
    : '"When"' ':' timetype ':' kvlist
    ;

stringlist
    : '[' QUOTEDSTRING (',' QUOTEDSTRING)* ']'
    ;

kvlist
    : '{' kv (',' kv)* '}'
    ;

kv
    : k ':' v
    ;

k
    : QUOTEDSTRING
    ;

v
    : QUOTEDSTRING | stringlist
    ;

timetype
    : '"timeEquals"'|'"timeAfter"'|'"timeBefore"'|'"timeBetween"'
    ;

QUOTEDSTRING
    : '"' ~'"'* '"'
    ;

WS
    : [ \r\n\t] + -> skip
    ;
