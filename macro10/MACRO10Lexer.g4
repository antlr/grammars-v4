lexer grammar MACRO10Lexer;

// Spaces and tabs are insignificant; a newline, however, is the normal
// statement terminator (section 1.1) and is kept as its own token. A
// backslash immediately before the line break is MACRO-10's statement
// continuation character (section 1.5: "the control left arrow, echoed as
// <-+, is used before the carriage return-line feed sequence"); this
// grammar spells that control character as a backslash and simply discards
// the escaped newline, folding the continued line into the current one.
CONTINUATION: '\\' '\r'? '\n' -> skip;
NEWLINE: ('\r'? '\n')+;
WS: [ \t]+ -> skip;

// A comment runs from ';' to end of line. It is matched (and discarded) as
// one token specifically so that bracket characters inside a comment (the
// manual explicitly warns against writing "<>" in a comment) are never seen
// by the parser as real grouping tokens.
COMMENT: ';' ~[\r\n]* -> skip;

// --- Pseudo-ops --------------------------------------------------------
// These are the assembler-control and data pseudo-ops documented in Chapter
// 2 and Chapter 3 of the manual. Ordinary machine-instruction mnemonics,
// monitor (UUO) calls, OPDEF'd operators and macro names are deliberately
// NOT reserved words here - see the README for why.
TITLE: 'TITLE';
SUBTTL: 'SUBTTL';
RELOC: 'RELOC';
LOC: 'LOC';
PHASE: 'PHASE';
DEPHASE: 'DEPHASE';
HISEG: 'HISEG';
TWOSEG: 'TWOSEG';
RADIX50: 'RADIX50';
SQUOZE: 'SQUOZE';
RADIX: 'RADIX';
DEC: 'DEC';
OCT: 'OCT';
EXP: 'EXP';
Z: 'Z';
BYTE: 'BYTE';
POINT: 'POINT';
IOWD: 'IOWD';
XWD: 'XWD';
ASCII: 'ASCII';
ASCIZ: 'ASCIZ';
SIXBIT: 'SIXBIT';
INTEGER: 'INTEGER';
ARRAY: 'ARRAY';
VAR: 'VAR';
BLOCK: 'BLOCK';
END: 'END';
LIT: 'LIT';
PRGEND: 'PRGEND';
PASS2: 'PASS2';
PURGE: 'PURGE';
XPUNGE: 'XPUNGE';
SUPPRESS: 'SUPPRESS';
ASUPPRESS: 'ASUPPRESS';
MLON: 'MLON';
MLOFF: 'MLOFF';
IFIDN: 'IFIDN';
IFDIF: 'IFDIF';
IFDEF: 'IFDEF';
IFNDEF: 'IFNDEF';
IFGE: 'IFGE';
IFLE: 'IFLE';
IFE: 'IFE';
IFG: 'IFG';
IFL: 'IFL';
IFN: 'IFN';
IF1: 'IF1';
IF2: 'IF2';
IFB: 'IFB';
IFNB: 'IFNB';
REPEAT: 'REPEAT';
OPDEF: 'OPDEF';
SYN: 'SYN';
DEFINE: 'DEFINE';
IRPC: 'IRPC';
IRP: 'IRP';
STOPI: 'STOPI';
UNIVERSAL: 'UNIVERSAL';
SEARCH: 'SEARCH';
EXTERN: 'EXTERN';
INTERN: 'INTERN';
ENTRY: 'ENTRY';

// --- Punctuation -------------------------------------------------------
// Longer/combined forms are listed first for readability; actual
// disambiguation is by length (maximal munch), so order here only matters
// for ties.
EQEQCOLON: '==:';
EQCOLON: '=:';
EQEQ: '==';
EQ: '=';
COLONCOLON: '::';
COLON: ':';
HASHHASH: '##';
HASH: '#';
LPAREN: '(';
RPAREN: ')';
LANGLE: '<';
RANGLE: '>';
LBRACK: '[';
RBRACK: ']';
COMMA: ',';
AT: '@';
AMP: '&';
BANG: '!';
PLUS: '+';
MINUS: '-';
STAR: '*';
SLASH: '/';
BACKSLASH: '\\';

// --- Radix-qualifier and shift operators --------------------------------
// The radix-override qualifiers ("the up-arrow followed by D, O, B, F, or
// L") and the glued binary left/right-shift operator ("B" immediately
// following a number, with no space, e.g. "10B32") are both combined with
// their neighboring character at the lexer level to avoid an otherwise
// unresolvable ambiguity against ordinary Radix-50 symbol names: see the
// README for the full explanation (the same technique used for the
// dimension-glued-to-"x" problem in this repository's mlir grammar). This
// grammar spells the qualifier's up-arrow as a caret ('^'), the modern
// rendering of the same character position in the 1963 ASCII charset that
// PDP-10 terminals of this era used for the "up arrow" key - the same
// historical quirk documented in this repository's ecl grammar for "_".
CARET_D: '^' [Dd];
CARET_O: '^' [Oo];
CARET_B: '^' [Bb];
CARET_F: '^' [Ff];
CARET_L: '^' [Ll];
CARET: '^';

fragment DIGIT: [0-9];

NUM_B: DIGIT+ [Bb];
NUM_K: DIGIT+ [Kk];
NUM_M: DIGIT+ [Mm];
NUM_G: DIGIT+ [Gg];

// A real (floating-point) constant needs at least one digit after the
// radix point, for the same reason a bare trailing dot is excluded in
// other grammars in this repository: without it, "17." directly preceding
// a non-digit becomes ambiguous against NUMBER "17" followed by the
// location-counter/symbol "." as two separate tokens. No confirmed example
// in the manual needs a bare trailing-dot form.
REAL: DIGIT+ '.' DIGIT+ FLOAT_EXP? | DIGIT+ FLOAT_EXP;
fragment FLOAT_EXP: [Ee] [+-]? DIGIT+;

NUMBER: DIGIT+;

// Quoted text constants. The manual documents that ASCII/ASCIZ/SIXBIT may
// use ANY non-blank character, chosen by the programmer, as the matching
// delimiter on both sides of the text; this grammar instead fixes the
// delimiter to one of the three characters the manual's own examples
// actually use ('/', '"', and the single quote, which doubles as the
// 5-or-6-character inline word literal delimiter) - see the README.
TEXT_SLASH: '/' ~[/\r\n]* '/';
TEXT_QUOTE: '"' ~["\r\n]* '"';
TEXT_APOS: '\'' ~['\r\n]* '\'';

// Symbols use the Radix-50 character set: the 26 letters, the 10 digits,
// and '$', '%', '.' - but a symbol may never begin with a digit (section
// 1.5.1), which is what keeps this rule from ever colliding with NUMBER,
// NUM_B/K/M/G, or REAL above.
SYMBOL: [A-Za-z$%.] [A-Za-z0-9$%.]*;
