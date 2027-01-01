/*
Perl 5 lexer (subset).

This lexer targets a large, common subset of real-world Perl 5 syntax; see the
grammar's README.md for exactly what is and is not covered. In particular:

  * Heredocs (<<EOF ... EOF) are NOT supported.
  * Quote-like operators (q, qq, qw, qr, m, s, tr/y) are only supported with the
    '/' and '{ }' delimiters; other custom delimiters (q(...), q!...!, etc.) are
    out of scope.
  * Only plain double-quoted "..." strings model interpolation (simple
    $name / @name / $name[idx] / $name{key} forms); qq//, qq{}, qr//, etc. are
    parsed as raw, non-interpolated text.
  * Bare /regex/ (without a leading `m`) is not supported, to avoid the classic
    division-vs-regex lexical ambiguity.
  * The bareword repetition operator `x` (e.g. `$s x 3`) is not supported: a
    context-free lexer cannot tell it apart from an ordinary identifier/variable
    named `x` (a very common name, e.g. `$x`), so supporting it as a keyword
    would break every such identifier instead.
*/
lexer grammar PerlLexer;

// ---------------- Whitespace / comments / misc skips ----------------

WS: [ \t\r\n]+ -> skip;

POD:
	'=' (
		'pod'
		| 'head1'
		| 'head2'
		| 'head3'
		| 'head4'
		| 'over'
		| 'item'
		| 'back'
		| 'begin'
		| 'end'
		| 'for'
		| 'encoding'
	) .*? '\n=cut' ~[\r\n]* -> skip;

COMMENT: '#' ~[\r\n]* -> skip;

DATA_SECTION: ('__END__' | '__DATA__') .*? EOF -> skip;

// ---------------- Quote-like operators (q, qq, qw, qr, m, s, tr/y) --------

fragment QBODY_SLASH: (~[/\\] | '\\' .)*;
fragment QBODY_BRACE: (~[{}\\] | '\\' .)*;

Q_SLASH: 'q' '/' QBODY_SLASH '/';
Q_BRACE: 'q' WSI? '{' QBODY_BRACE '}';
QQ_SLASH: 'qq' '/' QBODY_SLASH '/';
QQ_BRACE: 'qq' WSI? '{' QBODY_BRACE '}';
QW_SLASH: 'qw' '/' QBODY_SLASH '/';
QW_BRACE: 'qw' WSI? '{' QBODY_BRACE '}';
QR_SLASH: 'qr' '/' QBODY_SLASH '/' [a-zA-Z]*;
QR_BRACE: 'qr' WSI? '{' QBODY_BRACE '}' [a-zA-Z]*;

MATCH_SLASH: 'm' '/' QBODY_SLASH '/' [a-zA-Z]*;
MATCH_BRACE: 'm' WSI? '{' QBODY_BRACE '}' [a-zA-Z]*;

SUBST_SLASH: 's' '/' QBODY_SLASH '/' QBODY_SLASH '/' [a-zA-Z]*;
SUBST_BRACE: 's' WSI? '{' QBODY_BRACE '}' WSI? '{' QBODY_BRACE '}' [a-zA-Z]*;

TR_SLASH: ('tr' | 'y') '/' QBODY_SLASH '/' QBODY_SLASH '/' [a-zA-Z]*;
TR_BRACE: ('tr' | 'y') WSI? '{' QBODY_BRACE '}' WSI? '{' QBODY_BRACE '}' [a-zA-Z]*;

fragment WSI: [ \t]+;

// ---------------- Plain string literals ----------------

SQ_STRING: '\'' (ESC_SQ | ~['\\])* '\'';
fragment ESC_SQ: '\\' ('\\' | '\'');

DQ_STRING_START: '"' -> pushMode(STR_INTERP_D);

// ---------------- Numbers ----------------

fragment DIGIT: [0-9];
fragment DIGITS: DIGIT ('_'? DIGIT)*;

FLOAT:
	DIGITS '.' DIGITS ([eE] [+-]? DIGITS)?
	| DIGITS [eE] [+-]? DIGITS
	| '.' DIGITS ([eE] [+-]? DIGITS)?;

INT: '0x' [0-9a-fA-F] ('_'? [0-9a-fA-F])* | '0b' [01] ('_'? [01])* | DIGITS;

// ---------------- Sigil-prefixed special tokens ----------------

SIGIL_LASTIDX: '$#';

fragment SPECIAL_PUNCT_NAME: [_!@/\\,;.&`'+^0|];

SPECIAL_SCALAR_VAR: '$' SPECIAL_PUNCT_NAME;

// ---------------- Keywords ----------------

KW_MY: 'my';
KW_OUR: 'our';
KW_LOCAL: 'local';
KW_SUB: 'sub';
KW_PACKAGE: 'package';
KW_USE: 'use';
KW_NO: 'no';
KW_REQUIRE: 'require';
KW_IF: 'if';
KW_ELSIF: 'elsif';
KW_ELSE: 'else';
KW_UNLESS: 'unless';
KW_WHILE: 'while';
KW_UNTIL: 'until';
KW_FOR: 'for';
KW_FOREACH: 'foreach';
KW_DO: 'do';
KW_LAST: 'last';
KW_NEXT: 'next';
KW_REDO: 'redo';
KW_RETURN: 'return';
KW_SORT: 'sort';
KW_MAP: 'map';
KW_GREP: 'grep';
KW_PRINT: 'print';
KW_PRINTF: 'printf';
KW_SAY: 'say';
KW_DEFINED: 'defined';
KW_UNDEF: 'undef';
KW_EXISTS: 'exists';
KW_DELETE: 'delete';
KW_BLESS: 'bless';
KW_REF: 'ref';
KW_WANTARRAY: 'wantarray';
KW_EQ: 'eq';
KW_NE: 'ne';
KW_LT: 'lt';
KW_GT: 'gt';
KW_LE: 'le';
KW_GE: 'ge';
KW_CMP: 'cmp';
KW_AND: 'and';
KW_OR: 'or';
KW_NOT: 'not';
KW_XOR: 'xor';
KW_EVAL: 'eval';

// ---------------- Identifiers ----------------

IDENTIFIER: [A-Za-z_] [A-Za-z0-9_]* ('::' [A-Za-z_] [A-Za-z0-9_]*)*;

// ---------------- Operators / punctuation ----------------

ARROW: '->';
FATCOMMA: '=>';
INC: '++';
DEC: '--';
POW: '**';
MATCHBIND: '=~';
NOTMATCHBIND: '!~';
SPACESHIP: '<=>';
RANGE3: '...';
RANGE2: '..';
EQ: '==';
NE: '!=';
LE: '<=';
GE: '>=';
LT: '<';
GT: '>';
ANDAND: '&&';
OROR: '||';
DEFINEDOR: '//';
SHL: '<<';
SHR: '>>';

PLUSEQ: '+=';
MINUSEQ: '-=';
MULTEQ: '*=';
DIVEQ: '/=';
MODEQ: '%=';
POWEQ: '**=';
DOTEQ: '.=';
ANDANDEQ: '&&=';
OROREQ: '||=';
DEFINEDOREQ: '//=';
ANDEQ: '&=';
OREQ: '|=';
XOREQ: '^=';
SHLEQ: '<<=';
SHREQ: '>>=';

PLUS: '+';
MINUS: '-';
MULT: '*';
DIV: '/';
MOD: '%';
DOT: '.';
ASSIGN: '=';
NOT: '!';
QUESTION: '?';
COLON: ':';
SEMI: ';';
COMMA: ',';
LPAREN: '(';
RPAREN: ')';
LBRACE: '{';
RBRACE: '}';
LBRACKET: '[';
RBRACKET: ']';
AT: '@';
DOLLAR: '$';
AMP: '&';
PIPE: '|';
CARET: '^';
TILDE: '~';
BACKSLASH: '\\';

// ---------------- Double-quoted string interpolation ----------------

mode STR_INTERP_D;

DQ_STRING_END: '"' -> popMode;

DQ_ESCAPE: '\\' .;

// A simple interpolated variable: $name, @name, $name[idx] or $name{key}.
// The index/key text itself is not further decomposed (documented limitation).
DQ_INTERP_VAR:
	('$' | '@') [A-Za-z_] [A-Za-z0-9_]* ('::' [A-Za-z_] [A-Za-z0-9_]*)* (
		('[' ~[\]"]* ']')
		| ('{' ~[{}"]* '}')
	)?;

DQ_TEXT: ~["$@\\]+;

DQ_AT_LITERAL: '@';

DQ_DOLLAR_LITERAL: '$';
