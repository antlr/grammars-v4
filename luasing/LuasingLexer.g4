lexer grammar LuasingLexer;

// Byte-order mark, skipped wherever it appears (the real compiler strips a
// leading BOM before lexing).
BOM: '﻿' -> skip;

// Comments run from '#' to end of line. The real compiler rejects '//' and
// '/* */' as comment syntax with an explicit error; this grammar simply does
// not recognize them as comments (they lex as operators/other tokens), which
// is enough to keep them out of valid Luasing input without needing error
// actions.
COMMENT: '#' ~[\r\n]* -> skip;

// Newlines are significant: Luasing has no statement terminator other than
// end-of-line, so NEWLINE is a real token used by the parser rules.
NEWLINE: ('\r'? '\n')+;

// Other whitespace is insignificant.
WS: [ \t]+ -> skip;

// Keywords. Must precede ID so keyword spellings aren't lexed as identifiers.
TASK: 'task';
END: 'end';
GIVE: 'give';
WHEN: 'when';
OTHERWISE: 'otherwise';
WHILE: 'while';
REPEAT: 'repeat';
FOR: 'for';
IN: 'in';
MATCH: 'match';
CASE: 'case';
BREAK: 'break';
CONTINUE: 'continue';
MAKE: 'make';
CONST: 'const';
RECORD: 'record';
UNION: 'union';
PACKED: 'packed';
ENUM: 'enum';
ALIAS: 'alias';
EXPORT: 'export';
FOREIGN: 'foreign';
HEAP: 'heap';
AS: 'as';
MUT: 'mut';
SIZEOF: 'sizeof';
NULL_: 'null';
ZERO: 'zero';
TRUE_: 'true';
FALSE_: 'false';
NOT: 'not';
AND: 'and';
OR: 'or';
NOTHING: 'nothing';
POINTER: 'pointer';
BYTES: 'bytes';
NAMESPACE: 'namespace';
GLOBAL: 'global';
INCLUDE: 'include';

// 'integer'/'int' and 'real'/'float'/'double' are documented alternate
// spellings of the same two builtin types.
INTEGER_T: 'integer' | 'int';
REAL_T: 'real' | 'float' | 'double';
BOOLEAN_T: 'boolean';
TEXT_T: 'text';

// Fixed-width integer types.
U8: 'u8';
U16: 'u16';
U32: 'u32';
U64: 'u64';
I8: 'i8';
I16: 'i16';
I32: 'i32';
I64: 'i64';

// Multi-character operators must precede their single-character prefixes so
// maximal munch picks the longer token (order only matters for length ties,
// but listing them first keeps the file easy to read).
ARROW: '->';
RANGE: '..';
EQEQ: '==';
NEQ: '!=';
LE: '<=';
GE: '>=';
LSHIFT_ASSIGN: '<<=';
RSHIFT_ASSIGN: '>>=';
LSHIFT: '<<';
RSHIFT: '>>';
ANDAND: '&&';
OROR: '||';
PLUS_ASSIGN: '+=';
MINUS_ASSIGN: '-=';
STAR_ASSIGN: '*=';
SLASH_ASSIGN: '/=';
PERCENT_ASSIGN: '%=';
AMP_ASSIGN: '&=';
PIPE_ASSIGN: '|=';
CARET_ASSIGN: '^=';

DOT: '.';
LT: '<';
GT: '>';
ASSIGN: '=';
PLUS: '+';
MINUS: '-';
STAR: '*';
SLASH: '/';
PERCENT: '%';
AMP: '&';
PIPE: '|';
CARET: '^';
BANG: '!';
LPAREN: '(';
RPAREN: ')';
LBRACK: '[';
RBRACK: ']';
COMMA: ',';
COLON: ':';

// Integer literals. An underscore digit-group separator is only ever
// recognized between two digits of the same literal (it can never be the
// first or last character), which matches the real lexer's rule.
HEX_INT: '0x' HEXDIGIT ('_'? HEXDIGIT)*;
BIN_INT: '0b' [01] ('_'? [01])*;
DEC_INT: DIGIT ('_'? DIGIT)*;
fragment HEXDIGIT: [0-9a-fA-F];
fragment DIGIT: [0-9];

// Real literals require at least one fractional digit after the dot. The
// real language also allows a bare trailing dot ("1."), but that form is
// lexically ambiguous with the ".." range operator (e.g. "1..5" would
// otherwise maximally-munch as REAL_LIT "1." followed by DOT and "5" instead
// of DEC_INT "1", RANGE, DEC_INT "5"). Requiring a digit after the dot
// resolves the ambiguity without a semantic predicate; "1." must be written
// "1.0" in this grammar. See README for the full explanation.
REAL_LIT: DIGIT ('_'? DIGIT)* '.' DIGIT ('_'? DIGIT)* EXP? | DIGIT ('_'? DIGIT)* EXP;
fragment EXP: [eE] [+-]? DIGIT+;

// Ordinary string literals, single line, with the documented escapes.
STRING_LIT: '"' (ESCAPE | ~["\\\r\n])* '"';
fragment ESCAPE: '\\' ([nrt\\"] | 'x' HEXDIGIT HEXDIGIT | 'u' '{' HEXDIGIT+ '}');

// Template literals ("""...""") support "{expr}" interpolation and "\{"/"\}"
// escapes for literal braces in the real language. This grammar captures the
// whole template, including any interpolated expressions, as one opaque
// token rather than parsing the interpolation structurally - see README.
TEMPLATE_LIT: '"""' .*? '"""';

ID: [A-Za-z_][A-Za-z0-9_]*;
