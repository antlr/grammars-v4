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

// Parser grammar for LaTeX document source. Models the generic token-level
// structure common to every LaTeX document -- commands with optional and
// mandatory arguments, begin/end environments, group nesting, and math
// shifts -- rather than the semantics of any particular macro or package.
parser grammar LatexParser;

options {
    tokenVocab = LatexLexer;
}

latexFile
    : content* EOF
    ;

content
    : TEXT
    | group
    | environment
    | command
    | controlSymbol
    | mathInlineDollar
    | mathDisplayDollar
    | mathInlineParen
    | mathDisplayBracket
    | AMP
    | CARET
    | UNDERSCORE
    | TILDE
    | HASH
    | LBRACKET
    | RBRACKET
    ;

group
    : LBRACE content* RBRACE
    ;

optionalArgument
    : LBRACKET content* RBRACKET
    ;

command
    : COMMAND_NAME optionalArgument* group*
    ;

controlSymbol
    : CONTROL_SYMBOL
    ;

environment
    : BEGIN LBRACE environmentName RBRACE optionalArgument? group* content* END LBRACE environmentName RBRACE
    ;

environmentName
    : TEXT
    ;

mathInlineDollar
    : DOLLAR content* DOLLAR
    ;

mathDisplayDollar
    : DOLLARDOLLAR content* DOLLARDOLLAR
    ;

mathInlineParen
    : MATHOPEN_PAREN content* MATHCLOSE_PAREN
    ;

mathDisplayBracket
    : MATHOPEN_BRACKET content* MATHCLOSE_BRACKET
    ;
