/*
REBOL (1997) lexer grammar.

REBOL is a homoiconic, dialect-oriented language: almost everything written in
a REBOL script is literal *data* (blocks, words, numbers, strings, ...), and
"code" is simply a sequence of such values that the REBOL interpreter
evaluates left to right. This lexer therefore focuses on REBOL's value
syntax (words in their various forms, blocks/parens as delimiters, and the
common literal datatypes) rather than on any particular dialect (VID, PARSE,
etc.) built on top of that syntax -- see the grammar's README for the exact
subset covered.
*/
lexer grammar RebolLexer;

// ---------------------------------------------------------------------
// Whitespace and comments
// ---------------------------------------------------------------------

WS: [ \t\r\n]+ -> skip;

COMMENT: ';' ~[\r\n]* -> skip;

// ---------------------------------------------------------------------
// Fragments
// ---------------------------------------------------------------------

fragment DIGIT: [0-9];
fragment DIGIT_SEQ: DIGIT+;
fragment HEXDIGIT: [0-9A-Fa-f];
fragment ESCAPED: '^' .;
fragment MONTH_NAME: 'Jan' | 'Feb' | 'Mar' | 'Apr' | 'May' | 'Jun' | 'Jul' | 'Aug' | 'Sep' | 'Oct' | 'Nov' | 'Dec';

// The REBOL "word" character set: letters plus the common symbol
// characters REBOL allows in words (e.g. `foo?`, `set-word`, `+`, `<=`-like
// operator words are handled separately below since `<`/`>` double as tag
// delimiters).
fragment WORD_START_CHAR: [A-Za-z] | [?!*+=&|~_.-];
fragment WORD_CONT_CHAR: WORD_START_CHAR | DIGIT;
fragment WORD_TEXT: WORD_START_CHAR WORD_CONT_CHAR*;

// ---------------------------------------------------------------------
// Strings and quoted literals
// ---------------------------------------------------------------------

STRING: '"' (ESCAPED | ~["\\\r\n])* '"';

// REBOL's brace string literal, e.g. {multi-line text}. Braces nest.
BRACE_STRING: '{' (ESCAPED | BRACE_STRING | ~[{}])* '}';

// binary! literal, e.g. #{DEADBEEF}
BINARY: '#{' (HEXDIGIT | [ \t\r\n])* '}';

// char! literal, e.g. #"a", #"^/"
CHAR_LIT: '#"' (ESCAPED | ~["\\\r\n]) '"';

// tag! literal, e.g. <html>, </div>, <br/>
TAG: '<' ~[<>\r\n]+ '>';

// ---------------------------------------------------------------------
// Scheme-prefixed literals
// ---------------------------------------------------------------------

// url! literal. Restricted to a small set of common schemes so that an
// ordinary set-word such as `file:` is not misread as a URL.
URL:
	('http' | 'https' | 'ftp' | 'ftps' | 'mailto' | 'file' | 'tel' | 'rebol' | 'ssh' | 'git') ':' ~[ \t\r\n[\]{}()"<>;]*;

// email! literal, e.g. someone@example.com
EMAIL: WORD_TEXT '@' WORD_TEXT ('.' WORD_TEXT)+;

// ---------------------------------------------------------------------
// Numeric and date/time literals
// ---------------------------------------------------------------------

// money! literal, e.g. $19.99, $-5
MONEY: '$' '-'? DIGIT_SEQ ('.' DIGIT_SEQ)?;

// pair! literal, e.g. 100x200
PAIR: DIGIT_SEQ 'x' DIGIT_SEQ;

// tuple! literal, e.g. 1.2.3, 192.168.0.1 (3 or more dotted segments)
TUPLE: DIGIT_SEQ ('.' DIGIT_SEQ) ('.' DIGIT_SEQ)+;

// date! literal, e.g. 1-Jan-2000, 25-Dec-2024
DATE: DIGIT_SEQ '-' (MONTH_NAME | DIGIT_SEQ) '-' DIGIT_SEQ;

// time! literal, e.g. 12:30, 12:30:05, 12:30:05.5
TIME: DIGIT_SEQ ':' DIGIT_SEQ (':' DIGIT_SEQ ('.' DIGIT_SEQ)?)?;

// decimal! literal
DECIMAL: '-'? DIGIT_SEQ '.' DIGIT_SEQ ([eE] [+-]? DIGIT_SEQ)?;

// integer! literal
INTEGER: '-'? DIGIT_SEQ;

// issue! literal, e.g. #123, #red-card
ISSUE: '#' (WORD_TEXT | DIGIT_SEQ);

// file! literal, e.g. %file.txt, %/usr/local
FILE: '%' (WORD_TEXT | '/' WORD_TEXT (('/' | '.') WORD_TEXT)*);

// ---------------------------------------------------------------------
// Operator-style words that use characters excluded from WORD_TEXT
// ---------------------------------------------------------------------

LE: '<=';
GE: '>=';
NE: '<>';
LT: '<';
GT: '>';

// ---------------------------------------------------------------------
// Word forms
// ---------------------------------------------------------------------

// set-word!, e.g. foo:
SET_WORD: WORD_TEXT ':';

// get-word!, e.g. :foo
GET_WORD: ':' WORD_TEXT;

// lit-word!, e.g. 'foo
LIT_WORD: '\'' WORD_TEXT;

// path!, e.g. a/b/c, object/field, series/1, append/only
PATH: WORD_TEXT ('/' (WORD_TEXT | DIGIT_SEQ))+;

// refinement, e.g. /only, /local (standalone, not attached to a leading word)
REFINEMENT: '/' WORD_TEXT;

// plain word!, e.g. foo, print, +, -, *, =, ?, !
WORD: WORD_TEXT;

// bare slash used as the division word, e.g. `10 / 2`
SLASH: '/';

// ---------------------------------------------------------------------
// Delimiters
// ---------------------------------------------------------------------

LBRACK: '[';
RBRACK: ']';
LPAREN: '(';
RPAREN: ')';
