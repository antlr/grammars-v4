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
3. Neither the name of the copyright holder nor the names of its contributors
   may be used to endorse or promote products derived from this software
   without specific prior written permission.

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

/*
 * A deliberately partial grammar for a common, useful subset of Bash/POSIX
 * shell scripting. See bash/README.md for exactly what is and is not
 * covered.
 */
parser grammar BashParser;

options { tokenVocab = BashLexer; }

program
    : linebreak (completeCommand (newlineList completeCommand)* linebreak)? EOF
    ;

completeCommand
    : andOr (separatorOp andOr)* separatorOp?
    ;

separatorOp
    : AMP
    | SEMI
    ;

andOr
    : pipeline ( (AND_IF | OR_IF) linebreak pipeline )*
    ;

pipeline
    : BANG? pipeSequence
    ;

pipeSequence
    : command ( PIPE linebreak command )*
    ;

command
    : compoundCommand
    | functionDef
    | simpleCommand
    ;

compoundCommand
    : braceGroup
    | subshell
    | ifClause
    | forClause
    | whileClause
    | untilClause
    | caseClause
    ;

braceGroup
    : LBRACE compoundList RBRACE
    ;

subshell
    : LPAREN compoundList RPAREN
    ;

compoundList
    : linebreak term separatorOp? linebreak
    ;

term
    : andOr (separator andOr)*
    ;

separator
    : (AMP | SEMI) linebreak
    | newlineList
    ;

ifClause
    : IF compoundList THEN compoundList (ELIF compoundList THEN compoundList)* (ELSE compoundList)? FI
    ;

forClause
    : FOR WORD (linebreak IN wordList?)? sequentialSep doGroup
    ;

wordList
    : word+
    ;

sequentialSep
    : SEMI linebreak
    | newlineList
    ;

doGroup
    : DO compoundList DONE
    ;

whileClause
    : WHILE compoundList doGroup
    ;

untilClause
    : UNTIL compoundList doGroup
    ;

caseClause
    : CASE word linebreak IN linebreak caseItem* ESAC
    ;

caseItem
    : LPAREN? pattern (PIPE pattern)* RPAREN compoundList? (DSEMI linebreak)?
    ;

pattern
    : word
    ;

functionDef
    : FUNCTION WORD (LPAREN RPAREN)? linebreak functionBody
    | WORD LPAREN RPAREN linebreak functionBody
    ;

functionBody
    : compoundCommand
    ;

simpleCommand
    : assignment+ cmdName (word | redirect)*
    | assignment+
    | cmdName (word | redirect)*
    ;

cmdName
    : word
    ;

assignment
    : WORD ASSIGN word?
    ;

redirect
    : (LESS | GREAT | DGREAT | LESSAND | GREATAND | LESSGREAT | CLOBBER) word
    | (FD_LESS | FD_GREAT | FD_DGREAT | FD_LESSAND | FD_GREATAND) word
    ;

word
    : wordPart+
    ;

wordPart
    : WORD
    | DOLLAR_WORD
    | DOLLAR_BRACE
    | DOLLAR_PAREN
    | DOLLAR_ARITH
    | BACKTICK_SUBST
    | DOUBLE_QUOTE_STRING
    | SINGLE_QUOTE_STRING
    | ANSI_C_STRING
    | ASSIGN
    ;

newlineList
    : NEWLINE+
    ;

linebreak
    : newlineList?
    ;
