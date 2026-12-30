lexer grammar TidalLexer;

LBRACK: '[';
RBRACK: ']';
LANGLE: '<';
RANGLE: '>';
LBRACE: '{';
RBRACE: '}';
LPAREN: '(';
RPAREN: ')';

COMMA: ',';
PIPE: '|';
DOT: '.';
STAR: '*';
SLASH: '/';
BANG: '!';
AT: '@';
QUESTION: '?';
COLON: ':';
PERCENT: '%';
UNDERSCORE: '_';
TILDE: '~';

NUMBER: '-'? [0-9]+ ('.' [0-9]+)?;
NAME: [a-zA-Z] [a-zA-Z0-9_]*;

WS: [ \t\r\n]+ -> skip;
