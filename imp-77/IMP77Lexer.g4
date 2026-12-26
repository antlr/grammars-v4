lexer grammar IMP77Lexer;

// IMP-77 keywords are written "underlined" in the real language (section
// "Program Layout Conventions"), which this grammar, like the manual
// itself, represents simply as plain lower-case keywords. Keywords and
// identifiers are case-insensitive (same section).

fragment A: [aA];
fragment B: [bB];
fragment C: [cC];
fragment D: [dD];
fragment E: [eE];
fragment F: [fF];
fragment G: [gG];
fragment H: [hH];
fragment I: [iI];
fragment J: [jJ];
fragment K: [kK];
fragment L: [lL];
fragment M: [mM];
fragment N: [nN];
fragment O: [oO];
fragment P: [pP];
fragment Q: [qQ];
fragment R: [rR];
fragment S: [sS];
fragment T: [tT];
fragment U: [uU];
fragment V: [vV];
fragment W: [wW];
fragment X: [xX];
fragment Y: [yY];
fragment Z: [zZ];

AND: A N D;
ARRAY: A R R A Y;
BEGIN: B E G I N;
BYTE: B Y T E;
CONST: C O N S T;
CONSTANT: C O N S T A N T;
CONTINUE: C O N T I N U E;
CYCLE: C Y C L E;
DYNAMIC: D Y N A M I C;
ELSE: E L S E;
ENDOFLIST: E N D O F L I S T;
END: E N D;
EVENT: E V E N T;
EXIT: E X I T;
EXTERNAL: E X T E R N A L;
FALSEKW: F A L S E;
FILE: F I L E;
FINISH: F I N I S H;
FN: F N;
FOR: F O R;
FORMAT: F O R M A T;
FUNCTION: F U N C T I O N;
IF: I F;
INCLUDE: I N C L U D E;
INTEGER: I N T E G E R;
LIKE: L I K E;
LIST: L I S T;
LONG: L O N G;
MAP: M A P;
MONITOR: M O N I T O R;
NAME: N A M E;
NOT: N O T;
ON: O N;
OF: O F;
OR: O R;
OWN: O W N;
PREDICATE: P R E D I C A T E;
PROGRAM: P R O G R A M;
REAL: R E A L;
RECORD: R E C O R D;
REPEAT: R E P E A T;
RESULT: R E S U L T;
RETURN: R E T U R N;
ROUTINE: R O U T I N E;
SHORT: S H O R T;
SIGNAL: S I G N A L;
SPEC: S P E C;
START: S T A R T;
STOP: S T O P;
STRING: S T R I N G;
SWITCH: S W I T C H;
SYSTEM: S Y S T E M;
THEN: T H E N;
TRUEKW: T R U E;
UNLESS: U N L E S S;
UNTIL: U N T I L;
WHILE: W H I L E;

// --- Punctuation and operators --------------------------------------------

LPAREN: '(';
RPAREN: ')';
COMMA: ',';
COLON: ':';
SEMI: ';';
UNDERSCORE: '_';
DOT: '.';
PIPE: '|';
STAR: '*';
EQEQ: '==';
EQ: '=';
LARROW: '<-';
ARROW: '->';
LE: '<=';
LT: '<';
GE: '>=';
SHL: '<<';
SHR: '>>';
GT: '>';
NE: '#' | '\\=';
SLASHSLASH: '//';
SLASH: '/';
BSLASHBSLASH: '\\\\';
BSLASH: '\\';
AMP: '&';
BANGBANG: '!!';
BANG: '!';
PLUS: '+';
MINUS: '-';
AT: '@';

// --- Literals ---------------------------------------------------------------
// Section "Integer_Constants": a decimal constant, or a non-decimal
// constant of the form {decimal constant}_{digits-using-A-Z-as-10-35}.
// This grammar does not support spaces embedded inside a single numeric
// constant for legibility (e.g. "100 000 000") - see README.
fragment DIGIT: [0-9];
NUMBER: DIGIT+ ('.' DIGIT+)? ('@' [+-]? DIGIT+)? | DIGIT+ '_' [0-9A-Za-z]+;

// Section "Quotes": ' is the symbol (character) quote, " the string quote;
// an embedded quote is written as two consecutive quotes of the same kind.
CHARCONST: '\'' ('\'\'' | ~['\r\n])* '\'';
STRINGCONST: '"' ('""' | ~["])* '"';

// Identifiers: letters and digits only, starting with a letter (section
// "Identifiers") - no underscore, which this grammar reserves for the
// record-element-selection operator "_" (see "Record Element Selection").
SYMBOL: [a-zA-Z] [a-zA-Z0-9]*;

// Section "Null_Statements": a comment is introduced by the keyword
// "comment" or by '!' and runs to the end of the physical line. Since a
// semicolon does not terminate a comment, this lexer only ends it at a
// real newline.
LINECOMMENT: ('!' | C O M M E N T) ~[\r\n]* -> skip;

// Section "Continuation": a statement may continue onto the next physical
// line after a comma (handled by the parser, since COMMA is an ordinary
// token already) or by ending the line with the keyword "c" - this grammar
// treats a NEWLINE immediately following CCONT as insignificant by
// skipping it at the lexer level, since "c" only ever appears in that
// continuation role.
CCONT_NEWLINE: C '\r'? '\n' -> skip;

NEWLINE: '\r'? '\n';
WS: [ \t]+ -> skip;
