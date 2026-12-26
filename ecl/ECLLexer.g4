lexer grammar ECLLexer;

// Case-insensitive keyword letters (ECL keywords are case-insensitive).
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

IMPORT: I M P O R T;
EXPORT: E X P O R T;
SHARED: S H A R E D;
LOCAL: L O C A L;
FROM: F R O M;
AS: A S;
RECORD: R E C O R D;
ENDMACRO: E N D M A C R O;
END: E N D;
MODULE: M O D U L E;
FUNCTIONMACRO: F U N C T I O N M A C R O;
FUNCTION: F U N C T I O N;
MACRO: M A C R O;
TRANSFORM: T R A N S F O R M;
RETURN: R E T U R N;
SELF: S E L F;
TRUEKW: T R U E;
FALSEKW: F A L S E;
AND: A N D;
OR: O R;
NOT: N O T;
IN: I N;
BETWEEN: B E T W E E N;
DIV: D I V;
SET: S E T;
OF: O F;
NAMED: N A M E D;
UNSIGNED: U N S I G N E D;
CONST: C O N S T;

ASSIGN: ':=';
ARROW: '=>';
SPACESHIP: '<=>';
LE: '<=';
GE: '>=';
NE: '<>' | '!=';
SHL: '<<';
SHR: '>>';
DOTDOT: '..';
LT: '<';
GT: '>';
EQ: '=';
PLUS: '+';
MINUS: '-';
STAR: '*';
SLASH: '/';
PERCENT: '%';
AMP: '&';
PIPE: '|';
CARET: '^';
TILDE: '~';
DOLLAR: '$';
LPAREN: '(';
RPAREN: ')';
LBRACK: '[';
RBRACK: ']';
LBRACE: '{';
RBRACE: '}';
COMMA: ',';
SEMI: ';';
COLON: ':';
DOT: '.';

fragment STRPFX: (X | D | (U '8'?) | V | Q);

STRINGLIT:
    STRPFX? '\'\'\'' .*? '\'\'\''
  | STRPFX? '\'' ( '\\' . | ~['\\] )* '\''
  ;

NUMBER: [0-9]+ ('.' [0-9]+)? ([eE] [+-]? [0-9]+)?;

IDENT: [A-Za-z_][A-Za-z0-9_]*;

LINECOMMENT: '//' ~[\r\n]* -> skip;
BLOCKCOMMENT: '/*' .*? '*/' -> skip;

WS: [ \t\r\n]+ -> skip;
