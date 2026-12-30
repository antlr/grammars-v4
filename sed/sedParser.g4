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

parser grammar sedParser;

options { tokenVocab = sedLexer; }

program
    : stmts EOF
    ;

stmts
    : (stmt | sep)*
    ;

sep
    : SEMI
    | NEWLINE
    ;

stmt
    : command
    | labelDef
    ;

labelDef
    : COLON_CMD LABEL_TEXT
    ;

command
    : addressSpec? NOT? cmdBody
    ;

addressSpec
    : address (COMMA address2)?
    ;

address
    : NUMBER (TILDE NUMBER)?
    | DOLLAR
    | ADDR_REGEX
    ;

address2
    : NUMBER
    | DOLLAR
    | ADDR_REGEX
    | PLUS NUMBER
    | TILDE NUMBER
    ;

cmdBody
    : block
    | substCmd
    | transCmd
    | branchCmd
    | textCmd
    | fileCmd
    | simpleCmd
    ;

block
    : LBRACE stmts RBRACE
    ;

substCmd
    : S_CMD SLASH TEXT? SLASH TEXT? SLASH flags?
    ;

flags
    : (FLAGCHAR | WFILE)+
    ;

transCmd
    : Y_CMD SLASH TEXT? SLASH TEXT? SLASH
    ;

branchCmd
    : (B_CMD | T_CMD | TT_CMD) LABEL_TEXT?
    ;

textCmd
    : (A_CMD | I_CMD | C_CMD) INS_TEXT?
    ;

fileCmd
    : (R_CMD | W_CMD | RR_CMD | WW_CMD | E_CMD) FILENAME_TEXT?
    ;

simpleCmd
    : P_CMD
    | PP_CMD
    | D_CMD
    | DD_CMD
    | G_CMD
    | GG_CMD
    | H_CMD
    | HH_CMD
    | X_CMD
    | N_CMD
    | NN_CMD
    | EQ_CMD
    | Z_CMD
    | FF_CMD
    | Q_CMD NUMBER?
    | QQ_CMD NUMBER?
    | L_CMD NUMBER?
    ;
