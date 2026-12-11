/*
BSD 3-Clause License

Copyright (c) 2026 T.Hino(takahino)
All rights reserved.

Redistribution and use in source and binary forms, with or without
modification, are permitted provided that the following conditions are met:

1. Redistributions of source code must retain the above copyright notice, this
   list of conditions and the following disclaimer.

2. Redistributions in binary form must reproduce the above copyright notice,
   this list of conditions and the following disclaimer in the documentation
   and/or other materials provided with the distribution.

3. Neither the name of the copyright holder nor the names of its
   contributors may be used to endorse or promote products derived from
   this software without specific prior written permission.

THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS"
AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE
FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL
DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR
SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY,
OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
*/

/*
Lexer for the Curl language (the rich internet application language; see
README.md).

Curl source is text with embedded code: the top level and the body of
text-taking forms such as {bold ...} are text, and everything else inside
{...} is code. Which one applies is decided by the name at the head of the
curly expression, so the switching is done by CurlLexerBase:

- Modes. DEFAULT_MODE is text, CODE is code, RAW is the body of forms that
  are not interpreted at all ({stringify ...}, {curl-code ...}, ...). Every
  '{' pushes a mode and the matching '}' pops it. After a text-taking head,
  the lexer stays in CODE for the leading code arguments and for leading
  "name = value," keyword arguments, then switches the current curly
  expression to text.
- Keywords. Curl has no reserved words in the usual sense. The name right
  after '{' (the head) becomes IF, FOR, DEFINE_PROC, ... ; THEN, ELSE, AND,
  ... become keywords anywhere except right after '.'; LET / SET / DEF /
  FIELD become keywords only when they start a statement. CurlLexerBase
  sets these token types on IDENT.
- Tagged and counted comments and verbatim strings
  (|tag# ... #tag|, |20# ... #20|, |tag" ... "tag|, |15" ... "15|) are read
  by CurlLexerBase.
- '-' followed by white space (or the end of input) is binary MINUS,
  otherwise unary UMINUS ("a - b" and "10 -3"); "a-b" is one identifier.

White space and comments go to the hidden channel. The text of all tokens
except EOF, concatenated, is the original source.
*/

// $antlr-format alignTrailingComments true, columnLimit 150, maxEmptyLinesToKeep 1, reflowComments false, useTab false
// $antlr-format allowShortRulesOnASingleLine true, allowShortBlocksOnASingleLine true, minEmptyLines 0, alignSemicolons ownLine
// $antlr-format alignColons trailing, singleLineOverrulesHangingColon true, alignLexerCommands true, alignLabels true, alignTrailers true

lexer grammar CurlLexer;

options {
    superClass = CurlLexerBase;
}

// Token types that only CurlLexerBase assigns.
tokens {
    TEXT_HEAD,
    QUANTITY,
    OTHER,
    AND,
    OR,
    NOT,
    DIV,
    MOD,
    REM,
    ASA,
    ISA,
    THEN,
    ELSE,
    ELSEIF,
    DO,
    CATCH,
    FINALLY,
    CASE,
    IN,
    TO,
    BELOW,
    ABOVE,
    DOWNTO,
    STEP,
    KEY,
    AT,
    FROM,
    USING,
    COMPLETE,
    OF,
    DEFINE_PROC,
    PROC,
    DEFINE_CLASS,
    DEFINE_MACRO,
    METHOD,
    GETTER,
    SETTER,
    CONSTRUCTOR,
    FACTORY,
    INHERITS,
    IF,
    IF_NON_NULL,
    UNLESS,
    SWITCH,
    TYPE_SWITCH,
    FOR,
    WHILE,
    UNTIL,
    TRY,
    ON,
    VALUE,
    PROC_TYPE,
    LET,
    SET,
    DEF,
    FIELD
}

// ---------------------------------------------------------------------------
// Text (the top level and the body of text-taking heads)
// ---------------------------------------------------------------------------

WS: [\p{White_Space}]+ -> channel(HIDDEN);

// || to the end of the line
COMMENT: '||' ~[\r\n]* -> channel(HIDDEN);

// |# ... #|, |tag# ... #tag|, |" ... "|, |tag" ... "tag| (the body is read by CurlLexerBase)
VERBATIM: '|' IdentChar* [#"] { this.readBarBody(); };

// '|' is reserved in text; write \| instead
TEXT_BAR: '|' { this.reportError("reserved character '|' in text; write \\| instead"); } -> type(TEXT);

LBRACE: '{' { this.openBrace(); };

RBRACE: '}' { this.closeBrace(); };

// Up to white space, '{', '}' or '|'. A backslash escapes the next character (\{, \|, ...).
// A backslash with nothing after it can only be the last character of the input.
TEXT: ('\\' . | ~[\p{White_Space}{}|\\])+ '\\'? | '\\';

// ---------------------------------------------------------------------------
// Code
// ---------------------------------------------------------------------------

mode CODE;

CODE_WS       : [\p{White_Space}]+  -> channel(HIDDEN), type(WS);
CODE_COMMENT  : '||' ~[\r\n]*       -> channel(HIDDEN), type(COMMENT);
CODE_VERBATIM : '|' IdentChar* [#"] { this.readBarBody(); };
CODE_BAR      : '|'                 { this.reportError("misplaced reserved character '|' (a comment is ||, a verbatim string is |\"...\"|)"); } -> type(OTHER);
CODE_LBRACE   : '{'                 { this.openBrace(); };
CODE_RBRACE   : '}'                 { this.closeBrace(); };

LPAREN : '(' { this.enterGroup(); };
RPAREN : ')' { this.leaveGroup(); };
LBRACK : '[' { this.enterGroup(); };
RBRACK : ']' { this.leaveGroup(); };
COMMA  : ',' { this.onComma(); };

// An unterminated string runs to the end of the input.
STRING: '"' ('\\' . | ~["\\])* ('"' | '\\')? { this.checkStringClosed(); };

// 'a', '\n', '\'', and a backslash, 'u' and a code point in hex
CHAR     : '\'' ('\\' . [0-9a-fA-F]* | ~[\\]) '\'';
BAD_CHAR : '\'' { this.reportError("malformed character literal (write it as 'a')"); } -> type(OTHER);

// Numbers (10, 0x1F, 1.5e-3, 3u, 1.5f) and quantities (10pt, 2.5in, 50%, 5(m^2), 5f(pt)).
// CurlLexerBase changes the type to QUANTITY when there is a unit.
NUMBER: ([0-9]+ ('.' [0-9]+)? | '.' [0-9]+) Exponent? Unit? { this.classifyNumber(); };

ELLIPSIS : '...';
DOT      : '.';

MINUS  : '-' { this.isBinaryMinus() }?;
UMINUS : '-';

// Pattern variables of macros (?name), and the ? of ?:expression and ?{...}
MACRO_VAR : '?' [\p{Alpha}_] IdentChar*;
QUESTION  : '?';

// Keywords are identifiers whose type CurlLexerBase changes.
IDENT: IdentStart IdentChar* { this.classifyIdentifier(); };

EQEQ  : '==';
EQ    : '=';
NEQ   : '!=';
LE    : '<=';
LT    : '<';
GE    : '>=';
GT    : '>';
PLUS  : '+';
STAR  : '*';
SLASH : '/';
AMP   : '&';
COLON : ':';
HASH  : '#';

CODE_OTHER: . { this.reportError("character not allowed in Curl code"); } -> type(OTHER);

// ---------------------------------------------------------------------------
// Raw (the body of {stringify ...}, {curl-code ...}, {pattern ...}, ...):
// nothing is interpreted, nested braces are text, and the matching '}' closes it.
// ---------------------------------------------------------------------------

mode RAW;

RAW_WS       : [\p{White_Space}]+  -> channel(HIDDEN), type(WS);
RAW_COMMENT  : '||' ~[\r\n]*       -> channel(HIDDEN), type(COMMENT);
RAW_VERBATIM : '|' IdentChar* [#"] { this.readBarBody(); };
RAW_BAR      : '|'                 -> type(TEXT);
RAW_LBRACE   : '{'                 { this.rawOpen(); };
RAW_RBRACE   : '}'                 { this.rawClose(); };

// A string is one piece of text, so that a '}' in it does not close the form.
RAW_STRING : '"' ('\\' . | ~["\\])* ('"' | '\\')? -> type(TEXT);
RAW_TEXT   : ~[\p{White_Space}{}|"]+              -> type(TEXT);

// ---------------------------------------------------------------------------

// '@' starts the names of annotations used by library macros ({@AnnotationA "mark-a"}).
fragment IdentStart : [\p{Alpha}_@];
fragment IdentChar  : [\p{Alpha}\p{N}_?-];

// Only when digits follow (5em is a quantity in em).
fragment Exponent: [eE] '-'? [0-9]+;

fragment Unit: ([a-zA-Z0-9_]+ | '%') ('(' ~[)]* ')')? | '(' ~[)]* ')';