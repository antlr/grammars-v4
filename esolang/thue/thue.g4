/*
 [The "BSD licence"]
 Copyright (c) 2026 Tom Everett
 All rights reserved.

 Redistribution and use in source and binary forms, with or without
 modification, are permitted provided that the following conditions
 are met:
 1. Redistributions of source code must retain the above copyright
    notice, this list of conditions and the following disclaimer.
 2. Redistributions in binary form must reproduce the above copyright
    notice, this list of conditions and the following disclaimer in the
    documentation and/or other materials provided with the distribution.
 3. The name of the author may not be used to endorse or promote products
    derived from this software without specific prior written permission.

 THIS SOFTWARE IS PROVIDED BY THE AUTHOR ``AS IS'' AND ANY EXPRESS OR
 IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES
 OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED.
 IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR ANY DIRECT, INDIRECT,
 INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT
 NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
 DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
 THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
 (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF
 THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
*/

// A grammar for Thue, as described at https://esolangs.org/wiki/Thue
//
// A Thue program is a list of rewriting rules of the form
// <original>::=<substitution>, one per line, terminated by a line in which
// both sides of "::=" are empty (or consist only of whitespace), followed
// by the initial program state, a free-form string that may span multiple
// lines and runs to the end of the file.
//
// The substitution half of a rule may itself be empty (a deletion rule), may
// begin with '~' (the output form, "<original>::=~<text>"), or may be
// exactly ':::' (the input form, "<original>::=:::"). Both forms are
// documented on the page, but are not distinguished syntactically from
// ordinary substitution text here; see this grammar's README for details.

grammar thue;

program
    : rule_* initialState EOF
    ;

rule_
    : original = text? SEP substitution = text? EOL
    ;

initialState
    : (TEXT | SEP | EOL)*
    ;

text
    : TEXT+
    ;

SEP
    : '::='
    ;

EOL
    : [\r\n]+
    ;

TEXT
    : ~[\r\n]
    ;
