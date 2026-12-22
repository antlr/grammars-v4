lexer grammar HareLexer;

// Keywords, per the Hare specification's "Appendix A: Language syntax
// summary" lexical grammar ("keyword: one of ..."). Declared before
// IDENTIFIER so a keyword wins the tie over the identifier rule.
KW_ABORT       : 'abort';
KW_ALIGN       : 'align';
KW_ALLOC       : 'alloc';
KW_APPEND      : 'append';
KW_AS          : 'as';
KW_ASSERT      : 'assert';
KW_BOOL        : 'bool';
KW_BREAK       : 'break';
KW_CASE        : 'case';
KW_CONST       : 'const';
KW_CONTINUE    : 'continue';
KW_DEF         : 'def';
KW_DEFER       : 'defer';
KW_DELETE      : 'delete';
KW_DONE        : 'done';
KW_ELSE        : 'else';
KW_ENUM        : 'enum';
KW_EXPORT      : 'export';
KW_F32         : 'f32';
KW_F64         : 'f64';
KW_FALSE       : 'false';
KW_FN          : 'fn';
KW_FOR         : 'for';
KW_FREE        : 'free';
KW_I16         : 'i16';
KW_I32         : 'i32';
KW_I64         : 'i64';
KW_I8          : 'i8';
KW_IF          : 'if';
KW_INSERT      : 'insert';
KW_INT         : 'int';
KW_IS          : 'is';
KW_LEN         : 'len';
KW_LET         : 'let';
KW_MATCH       : 'match';
KW_NEVER       : 'never';
KW_NOMEM       : 'nomem';
KW_NULL        : 'null';
KW_NULLABLE    : 'nullable';
KW_OFFSET      : 'offset';
KW_OPAQUE      : 'opaque';
KW_RETURN      : 'return';
KW_RUNE        : 'rune';
KW_SIZE        : 'size';
KW_STATIC      : 'static';
KW_STR         : 'str';
KW_STRUCT      : 'struct';
KW_SWITCH      : 'switch';
KW_TRUE        : 'true';
KW_TYPE        : 'type';
KW_U16         : 'u16';
KW_U8          : 'u8';
KW_U32         : 'u32';
KW_U64         : 'u64';
KW_UINT        : 'uint';
KW_UINTPTR     : 'uintptr';
KW_UNION       : 'union';
KW_USE         : 'use';
KW_VAARG       : 'vaarg';
KW_VAEND       : 'vaend';
KW_VALIST      : 'valist';
KW_VASTART     : 'vastart';
KW_VOID        : 'void';
KW_YIELD       : 'yield';

// Attributes. The specification groups these as one lexical token class
// ("attribute: one of @fini @init @packed @symbol @test @threadlocal
// @undefined"), but each one is only valid in a different, specific
// grammar position (a function attribute, a struct qualifier, a global
// declaration qualifier, an initializer marker...), so this grammar gives
// each its own token to let the parser route them correctly -- a
// straightforward grouping choice, not a change in what is accepted.
AT_FINI        : '@fini';
AT_INIT        : '@init';
AT_PACKED      : '@packed';
AT_SYMBOL      : '@symbol';
AT_TEST        : '@test';
AT_THREADLOCAL : '@threadlocal';
AT_UNDEFINED   : '@undefined';

// invalid-attribute: @ name -- any other '@name' token. Declared after the
// fixed attribute names above so a real attribute name wins the tie.
INVALID_ATTRIBUTE: '@' IDENTIFIER;

// annotation: #[ identifier annotation-tokensopt ]. annotation-tokens is a
// "balanced list of tokens", which isn't a regular-language construct, so
// HASH_LBRACKET is lexed as its own token and the balanced-token-tree
// structure is handled at the parser level (see the `annotation` rule).
HASH_LBRACKET: '#[';

UNDERSCORE: '_';

// identifier / name, per the spec's lexical grammar: identifier is
// nondigit alnum*; name (a possibly `::`-qualified path) is a parser-level
// concept built from identifiers and is modeled in HareParser.g4.
fragment NONDIGIT: [a-zA-Z_];
fragment ALNUM: [a-zA-Z_0-9];
IDENTIFIER: NONDIGIT ALNUM*;

// Numeric literals.
fragment DEC_DIGIT: [0-9];
fragment NONZERO_DEC_DIGIT: [1-9];
fragment HEX_DIGIT: [0-9a-fA-F];
fragment OCT_DIGIT: [0-7];
fragment BIN_DIGIT: [01];

fragment DECIMAL_DIGITS_WITHOUT_SEPARATORS: DEC_DIGIT+;
fragment DECIMAL_DIGITS: DEC_DIGIT ('_'? DEC_DIGIT)*;
fragment NONZERO_DECIMAL_DIGITS: '0' | NONZERO_DEC_DIGIT ('_'? DEC_DIGIT)*;
fragment HEX_DIGITS: HEX_DIGIT ('_'? HEX_DIGIT)*;
fragment OCTAL_DIGITS: OCT_DIGIT ('_'? OCT_DIGIT)*;
fragment BINARY_DIGITS: BIN_DIGIT ('_'? BIN_DIGIT)*;

fragment SIGN: [+-];
fragment DECIMAL_EXPONENT_CHAR: [eE];
fragment BINARY_EXPONENT_CHAR: [pP];
fragment DECIMAL_EXPONENT: DECIMAL_EXPONENT_CHAR SIGN? DECIMAL_DIGITS_WITHOUT_SEPARATORS;
fragment BINARY_EXPONENT: BINARY_EXPONENT_CHAR SIGN? DECIMAL_DIGITS_WITHOUT_SEPARATORS;
fragment POSITIVE_DECIMAL_EXPONENT: DECIMAL_EXPONENT_CHAR '+'? DECIMAL_DIGITS_WITHOUT_SEPARATORS;

fragment INTEGER_SUFFIX: 'i8' | 'i16' | 'i32' | 'i64' | 'u8' | 'u16' | 'u32' | 'u64' | 'i' | 'u' | 'z';
fragment FLOATING_SUFFIX: 'f32' | 'f64';

FLOATING_LITERAL:
    NONZERO_DECIMAL_DIGITS '.' DECIMAL_DIGITS DECIMAL_EXPONENT? FLOATING_SUFFIX?
    | NONZERO_DECIMAL_DIGITS DECIMAL_EXPONENT? FLOATING_SUFFIX
    | '0x' HEX_DIGITS '.' HEX_DIGITS BINARY_EXPONENT FLOATING_SUFFIX?
    | '0x' HEX_DIGITS BINARY_EXPONENT FLOATING_SUFFIX?
;

INTEGER_LITERAL:
    '0x' HEX_DIGITS INTEGER_SUFFIX?
    | '0o' OCTAL_DIGITS INTEGER_SUFFIX?
    | '0b' BINARY_DIGITS INTEGER_SUFFIX?
    | NONZERO_DECIMAL_DIGITS POSITIVE_DECIMAL_EXPONENT? INTEGER_SUFFIX?
;

fragment NAMED_ESCAPE: '\\' [0abfnrtv\\'"];
fragment ESCAPE_SEQUENCE:
    NAMED_ESCAPE
    | '\\x' HEX_DIGIT HEX_DIGIT
    | '\\u' HEX_DIGIT HEX_DIGIT HEX_DIGIT HEX_DIGIT
    | '\\U' HEX_DIGIT HEX_DIGIT HEX_DIGIT HEX_DIGIT HEX_DIGIT HEX_DIGIT HEX_DIGIT HEX_DIGIT
;

RUNE_LITERAL: '\'' (ESCAPE_SEQUENCE | ~['\\]) '\'';

// string-literal is string-section+ at the parser level (adjacent string
// sections concatenate); the lexer only produces individual sections.
STRING_SECTION:
    '"' (ESCAPE_SEQUENCE | ~["\\])* '"'
    | '`' ~[`]* '`'
;

LINE_COMMENT: '//' ~[\r\n]* -> channel(HIDDEN);

WHITESPACE: [ \t\r\n]+ -> channel(HIDDEN);

// Operators, per the spec's lexical "operator: one of ..." list.
NEQ         : '!=';
NOT         : '!';
MOD_ASSIGN  : '%=';
MOD         : '%';
LAND_ASSIGN : '&&=';
LAND        : '&&';
AND_ASSIGN  : '&=';
AMP         : '&';
LPAREN      : '(';
RPAREN      : ')';
MUL_ASSIGN  : '*=';
STAR        : '*';
PLUS_ASSIGN : '+=';
PLUS        : '+';
COMMA       : ',';
MINUS_ASSIGN: '-=';
MINUS       : '-';
ELLIPSIS    : '...';
RANGE       : '..';
DOT         : '.';
DIV_ASSIGN  : '/=';
SLASH       : '/';
DCOLON      : '::';
COLON       : ':';
SEMI        : ';';
SHL_ASSIGN  : '<<=';
SHL         : '<<';
LE          : '<=';
LT          : '<';
EQ          : '==';
FATARROW    : '=>';
ASSIGN      : '=';
GE          : '>=';
SHR_ASSIGN  : '>>=';
SHR         : '>>';
GT          : '>';
QUESTION    : '?';
LBRACKET    : '[';
RBRACKET    : ']';
XOR_ASSIGN  : '^=';
LXOR_ASSIGN : '^^=';
LXOR        : '^^';
CARET       : '^';
LBRACE      : '{';
OR_ASSIGN   : '|=';
LOR_ASSIGN  : '||=';
LOR         : '||';
PIPE        : '|';
RBRACE      : '}';
TILDE       : '~';
