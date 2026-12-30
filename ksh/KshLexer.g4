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
 * A deliberately partial lexer for a common, useful subset of KornShell
 * (ksh) scripting, modeled closely on the sibling `bash` grammar's lexer
 * since ksh and POSIX-era bash share most of their core syntax. See
 * ksh/README.md for exactly what is and is not covered, and for how this
 * differs in scope from `bash`. As in the bash lexer, `$(...)`, `$((...))`,
 * `${...}` and backtick substitutions are each captured whole as a single
 * token (no nested expansions of the same kind, and no literal unescaped
 * closing delimiter inside them) rather than being recursively re-lexed, to
 * keep the grammar from having to model full shell word-splitting. The same
 * "opaque token" approach is used here for ksh's `((...))` arithmetic
 * command and `[[...]]` extended test command.
 */
lexer grammar KshLexer;

// ---------------------------------------------------------------------
// Line continuation / whitespace / comments
// ---------------------------------------------------------------------

LINE_CONT   : '\\' '\r'? '\n' -> skip ;
WS          : [ \t]+ -> skip ;
NEWLINE     : '\r'? '\n' ;
COMMENT     : '#' ~[\r\n]* -> channel(HIDDEN) ;

// ---------------------------------------------------------------------
// ksh-specific compound forms, captured whole (see note above).
// ---------------------------------------------------------------------

ARITH_CMD   : '((' .*? '))' ;
EXT_TEST    : '[[' .*? ']]' ;

// ---------------------------------------------------------------------
// Expansions / substitutions, captured whole.
// ---------------------------------------------------------------------

DOLLAR_ARITH  : '$((' .*? '))' ;
DOLLAR_PAREN  : '$(' ~[)]* ')' ;
DOLLAR_BRACE  : '$' '{' ~[}]* '}' ;
DOLLAR_WORD
    : '$' [a-zA-Z_][a-zA-Z_0-9]*
    | '$' [0-9@*#?$!_-]
    ;
BACKTICK_SUBST : '`' ~[`]* '`' ;

// ---------------------------------------------------------------------
// Quoting
// ---------------------------------------------------------------------

fragment DQ_ESC  : '\\' [$`"\\\r\n] ;
fragment DQ_CHAR : DQ_ESC | ~["\\] ;

DOUBLE_QUOTE_STRING : '"' DQ_CHAR* '"' ;
SINGLE_QUOTE_STRING : '\'' ~[']* '\'' ;
ANSI_C_STRING       : '$\'' ( '\\' . | ~['\\] )* '\'' ;

// ---------------------------------------------------------------------
// Operators / punctuation
// ---------------------------------------------------------------------

AND_IF      : '&&' ;
OR_IF       : '||' ;
DSEMI       : ';;' ;
DLESS       : '<<' ;
DGREAT      : '>>' ;
LESSAND     : '<&' ;
GREATAND    : '>&' ;
LESSGREAT   : '<>' ;
CLOBBER     : '>|' ;

// File-descriptor-prefixed redirections (e.g. `2>file`, `2>&1`). Matched as
// single tokens so the grammar never has to choose between treating a bare
// digit as a plain word or as a redirection's file descriptor.
FD_LESS     : [0-9]+ '<' ;
FD_GREAT    : [0-9]+ '>' ;
FD_DGREAT   : [0-9]+ '>>' ;
FD_LESSAND  : [0-9]+ '<&' ;
FD_GREATAND : [0-9]+ '>&' ;

AMP         : '&' ;
SEMI        : ';' ;
LPAREN      : '(' ;
RPAREN      : ')' ;
LBRACE      : '{' ;
RBRACE      : '}' ;
LESS        : '<' ;
GREAT       : '>' ;
PIPE        : '|' ;
BANG        : '!' ;
ASSIGN      : '=' ;

// ---------------------------------------------------------------------
// Keywords. Reserved words are only treated specially by the parser when
// they appear in command position; lexically each is a single token.
// ---------------------------------------------------------------------

IF          : 'if' ;
THEN        : 'then' ;
ELIF        : 'elif' ;
ELSE        : 'else' ;
FI          : 'fi' ;
FOR         : 'for' ;
IN          : 'in' ;
WHILE       : 'while' ;
UNTIL       : 'until' ;
DO          : 'do' ;
DONE        : 'done' ;
CASE        : 'case' ;
ESAC        : 'esac' ;
FUNCTION    : 'function' ;
SELECT      : 'select' ;

// ---------------------------------------------------------------------
// Bare words: command names, arguments, filenames, variable names,
// case patterns. Kept deliberately permissive. This also covers ksh
// builtins like `typeset`, `integer`, `print`, `let`, and `.`/`exec` since
// they are ordinary command names, not reserved words, to this grammar.
// ---------------------------------------------------------------------

// A backslash escaping a line terminator (shell line continuation, e.g.
// `cmd \` at end of line) must consume the whole terminator (`\r\n` or
// `\n`), not just one character of it -- otherwise an escaped CRLF (as
// produced by a Windows/CRLF checkout) only swallows the `\r`, leaving a
// bare `\n` that breaks the word/line boundary.
fragment WORD_ESC : '\\' ('\r'? '\n' | .) ;
fragment WORD_CHAR
    : WORD_ESC
    | ~[ \t\r\n|&;()<>{}$'"`\\#=]
    ;

WORD : WORD_CHAR+ ;
