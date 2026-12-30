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

// Lexer grammar for the Blood programming language (https://blood-lang.org/).
lexer grammar BloodLexer;

// Keywords
FN            : 'fn';
PUB           : 'pub';
PRIV          : 'priv';
LET           : 'let';
MUT           : 'mut';
MOVE          : 'move';
VIEW          : 'view';
STRUCT        : 'struct';
ENUM          : 'enum';
TRAIT         : 'trait';
IMPL          : 'impl';
CONST         : 'const';
TYPE          : 'type';
TEST          : 'test';
SERVICE       : 'service';
LAYER         : 'layer';
NAMESPACE     : 'namespace';
IF            : 'if';
ELSE          : 'else';
MATCH         : 'match';
WHILE         : 'while';
FOR           : 'for';
LOOP          : 'loop';
IN            : 'in';
CONTINUE      : 'continue';
RETURN        : 'return';
BREAK         : 'break';
TRY           : 'try';
CATCH         : 'catch';
DEFER         : 'defer';
ERRDEFER      : 'errdefer';
IS            : 'is';
AS            : 'as';
NEEDS         : 'needs';
FAILS         : 'fails';
REQUIRES      : 'requires';
ENSURES       : 'ensures';
WHERE         : 'where';
FROM          : 'from';
ASSERT        : 'assert';
FAIL          : 'fail';
QUOTE         : 'quote';
TRUE          : 'true';
FALSE         : 'false';
SELF          : 'self';
SELFTYPE      : 'Self';

// Punctuation / operators
LPAREN        : '(';
RPAREN        : ')';
LBRACE        : '{';
RBRACE        : '}';
LBRACKET      : '[';
RBRACKET      : ']';
COMMA         : ',';
SEMI          : ';';
COLONCOLON    : '::';
COLON         : ':';
ARROW         : '->';
FATARROW      : '=>';
DOTDOTEQ      : '..=';
DOTDOTDOT     : '...';
DOTDOT        : '..';
DOT           : '.';
QUESTIONQUESTION : '??';
QUESTION      : '?';
AT            : '@';
DOLLAR        : '$';

EQEQ          : '==';
NEQ           : '!=';
LE            : '<=';
GE            : '>=';
SHLEQ         : '<<=';
SHREQ         : '>>=';
SHL           : '<<';
SHR           : '>>';
ANDAND        : '&&';
OROR          : '||';
PLUSEQ        : '+=';
MINUSEQ       : '-=';
STAREQ        : '*=';
SLASHEQ       : '/=';
PERCENTEQ     : '%=';
ANDEQ         : '&=';
OREQ          : '|=';
CARETEQ       : '^=';
EQ            : '=';
LT            : '<';
GT            : '>';
PLUS          : '+';
MINUS         : '-';
STAR          : '*';
SLASH         : '/';
PERCENT       : '%';
AMP           : '&';
PIPE          : '|';
CARET         : '^';
TILDE         : '~';
BANG          : '!';

// Literals
FLOAT_LIT
    : DEC_DIGITS '.' DEC_DIGITS EXPONENT? '_'? FLOAT_SUFFIX?
    | DEC_DIGITS EXPONENT '_'? FLOAT_SUFFIX?
    | DEC_DIGITS '_'? FLOAT_SUFFIX
    ;

INTEGER_LIT
    : '0' [xX] HEX_DIGITS INT_SUFFIX?
    | '0' [oO] OCT_DIGITS INT_SUFFIX?
    | '0' [bB] BIN_DIGITS INT_SUFFIX?
    | DEC_DIGITS INT_SUFFIX?
    ;

fragment FLOAT_SUFFIX : 'f32' | 'f64';
fragment INT_SUFFIX : 'u8' | 'u16' | 'u32' | 'u64' | 'i8' | 'i16' | 'i32' | 'i64';
fragment EXPONENT : [eE] [+-]? DEC_DIGITS;
fragment DEC_DIGITS : [0-9] ([0-9_]* [0-9])?;
fragment HEX_DIGITS : [0-9a-fA-F] ([0-9a-fA-F_]* [0-9a-fA-F])?;
fragment OCT_DIGITS : [0-7] ([0-7_]* [0-7])?;
fragment BIN_DIGITS : [01] ([01_]* [01])?;

BLOCK_STRING_LIT
    : '"""' .*? '"""'
    ;

RAW_STRING_LIT
    : 'r"' .*? '"'
    | 'r#"' .*? '"#'
    | 'r##"' .*? '"##'
    | 'r###"' .*? '"###'
    ;

BYTES_STRING_LIT
    : 'b"' (ESCAPE_SEQUENCE | ~["\\\r\n])* '"'
    ;

CSTR_STRING_LIT
    : 'c"' (ESCAPE_SEQUENCE | ~["\\\r\n])* '"'
    ;

STRING_LIT
    : '"' (ESCAPE_SEQUENCE | ~["\\\r\n])* '"'
    ;

CHAR_LIT
    : '\'' (ESCAPE_SEQUENCE | ~['\\\r\n]) '\''
    ;

fragment ESCAPE_SEQUENCE
    : '\\' ["'\\nrt0]
    | '\\x' [0-9a-fA-F] [0-9a-fA-F]
    | '\\u{' '+'? [0-9a-fA-F]+ '}'
    ;

RAW_IDENTIFIER
    : 'r#' [A-Za-z_] [A-Za-z0-9_]*
    ;

IDENTIFIER
    : [A-Za-z_] [A-Za-z0-9_]*
    ;

SHEBANG
    : '#!' ~[\r\n]* -> skip
    ;

DOC_COMMENT
    : '///' ~[\r\n]* -> skip
    ;

LINE_COMMENT
    : '//' ~[\r\n]* -> skip
    ;

WS
    : [ \t\r\n]+ -> skip
    ;
