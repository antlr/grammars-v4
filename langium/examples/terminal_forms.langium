grammar TerminalForms

entry Model:
    (words+=WORD | numbers+=NUMBER | strs+=QSTRING)*;

terminal WORD: LETTER+;
terminal fragment LETTER: 'a'..'z' | 'A'..'Z';
terminal NUMBER returns number: ('0'..'9')+;
terminal QSTRING: '"' (!'"')* '"';
terminal LINE: .* '->' .;

hidden terminal WS: /\s+/;
