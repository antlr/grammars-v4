/*
BSD License

SAKO grammar for ANTLR4.

SAKO ("System Automatycznego KOdowania" - "Automatic Coding System") is a
1959-60 Polish numerical-computation programming language, designed by a
team at the ZAM division of the Polish Academy of Sciences, originally for
the XYZ/ZAM-2 computers and later ported to ZAM-21, ZAM-41, and Mińsk-22.
All keywords are Polish words. See README.md for sourcing details and scope
notes, and docs/szmelter-balinska-1971-sako.pdf for the manual this grammar
was built from.
*/

lexer grammar SakoLexer;

// ---------------------------------------------------------------------------
// Keywords
//
// These are reserved words of the language's teletype vocabulary. A small
// number of them (Z, NA, DO, OD, TAK) are short enough that they could
// collide with a one- or two-letter SAKO variable name; see README.md Notes
// for this scope limitation.
// ---------------------------------------------------------------------------

WYJSCIE       : 'WYJŚCIE' ;
PROBLEM       : 'PROBLEM' ;
SAKO          : 'SAKO' ;
PROGRAM       : 'PROGRAM' ;
NIWELUJ       : 'NIWELUJ' ;
NADMIARY      : 'NADMIARY' ;
TAK           : 'TAK' ;
TRANSLACJA    : 'TRANSLACJA' ;
CZYTAJ        : 'CZYTAJ' ;
DRUKUJ        : 'DRUKUJ' ;
LINIA         : 'LINIA' ;
SPACJA        : 'SPACJA' ;
GDY           : 'GDY' ;
INACZEJ       : 'INACZEJ' ;
NASTEPNY      : 'NASTĘPNY' ;
SKOCZ         : 'SKOCZ' ;
IDZ           : 'IDZ' ;
ROZDZIALU     : 'ROZDZIAŁU' ;
ROZDZIAL      : 'ROZDZIAŁ' ;
PODPROGRAM    : 'PODPROGRAM' ;
PODSTAW       : 'PODSTAW' ;
WROC          : 'WROC' | 'WRÓC' ;
POWTORZ       : 'POWTORZ' | 'POWTÓRZ' ;
BLOK          : 'BLOK' ;
STRUKTURA     : 'STRUKTURA' ;
CALKOWITE     : 'CAŁKOWITE' ;
PISZ          : 'PISZ' ;
NA            : 'NA' ;
BEBEN         : 'BEBEN' | 'BĘBEN' ;
BEBNA         : 'BEBNA' | 'BĘBNA' ;
Z             : 'Z' ;
OD            : 'OD' ;
DO            : 'DO' ;
STOP          : 'STOP' ;
KONIEC        : 'KONIEC' ;
DANE          : 'DANE' ;

// ---------------------------------------------------------------------------
// TEKST is special: "TEKST :" always occupies a whole line by itself, and
// the *following* line is printed verbatim, whatever characters (including
// other keywords, '=', spaces, Polish letters) it contains. Lexing the
// keyword, colon, end-of-line and the entire literal line as one token
// avoids having that literal text be re-tokenized against the keyword list
// above.
// ---------------------------------------------------------------------------

TEKST_LINE : 'TEKST' [ \t]* ':' [ \t]* [\r\n]+ ~[\r\n]* ;

// ---------------------------------------------------------------------------
// Literals
// ---------------------------------------------------------------------------

NUMBER
    : ( [0-9]+ ( '.' [0-9]* )? | '.' [0-9]+ ) ( [Ee] [+-]? [0-9]+ )?
    ;

IDENTIFIER
    : [A-ZŁŚŻŹĆŃÓĄĘ] [A-ZŁŚŻŹĆŃÓĄĘ0-9]*
    ;

// ---------------------------------------------------------------------------
// Punctuation / operators
// ---------------------------------------------------------------------------

PLUS   : '+' ;
MINUS  : '-' ;
MUL    : '$' ;
DIV    : '/' ;
GT     : ']' ;
EQ     : '=' ;
LPAREN : '(' ;
RPAREN : ')' ;
COMMA  : ',' ;
COLON  : ':' ;
DOT    : '.' ;
STAR   : '*' ;
SEMI   : ';' ;

// ---------------------------------------------------------------------------
// Whitespace / line endings
// ---------------------------------------------------------------------------

NL  : [\r\n]+ -> skip ;
WS  : [ \t]+ -> skip ;
