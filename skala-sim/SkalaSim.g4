/*
SKALA-SIM grammar.

IMPORTANT: this is NOT a grammar for the real 1986 Chernobyl SKALA reactor-monitoring
computer's software. The real SKALA/V-3M instruction set and software were never
publicly released, and no source code or formal language specification for them is
known to exist outside classified or lost Soviet archives.

This grammar instead models the operator-console command codes and printed-output
formats documented by the open-source "skala-simulator" project
(https://github.com/renderedsheep/skala-simulator), which is itself an admitted,
partly-invented 2020s reconstruction built from the Chornobyl Family video series,
INSAG-7, Karpan's writings, and a surviving DREG printout -- not a recovered
historical artifact. See README.md for the full honesty caveat.

The REQUEST/WRITE/RUN/INTERRUPT command statements are this grammar's own textual
transcript convention for the real console's physical keypad actions (the real
device has no typed command language at all -- operators pressed labeled keys).
The teletype/DREG/PRIZMA/regulator-log output-line statements follow the printed
text formats as documented in the simulator project's training manual.
*/
grammar SkalaSim;

session : stmt+ EOF ;

stmt
    : requestStmt
    | writeStmt
    | runStmt
    | interruptStmt
    | teletypeAlarmStmt
    | teletypeSetpointStmt
    | dregCycleStmt
    | dregSignalStmt
    | prizmaFlagStmt
    | regulatorLogStmt
    | commentStmt
    ;

// --- Operator console input (this grammar's own transcript serialization) ---

requestStmt      : 'REQUEST' CODE ('SET' INT)? ;
writeStmt        : 'WRITE' CODE SETPOINTTYPE value ;
runStmt          : 'RUN' 'PROGRAM' INT ('SUBPROGRAM' INT)? ;
interruptStmt    : 'INTERRUPT' 'PROGRAM' INT ;

value : NUMBER | INT ;
unit  : (TEXT | SLASH | SUP2 | SUP3)+ ;

// --- Printed/teletype output formats (documented in the simulator's manual) ---

teletypeAlarmStmt    : TIME 'АВАР' 'ЗАЩИТА' INT ;
teletypeSetpointStmt : TIME CODE SETPOINTTYPE SETPOINTACTION value unit SIGNEDPCT ;
dregCycleStmt        : '№' DREGNUM ;
dregSignalStmt       : SIGVAL (CODE | TEXT)+ ;
prizmaFlagStmt       : 'ОЗР' 'МЕНЕЕ' INT ;
regulatorLogStmt     : INT REGDIR ;

// Free-text comment line for example-file readability; not part of the real system.
commentStmt : COMMENT ;

// --- Lexer ---

// Keywords (English, synthesized for this grammar's transcript convention).
// ANTLR4 automatically gives literal-string tokens used above priority over the
// generic TEXT rule below at equal match length, so no explicit ordering is needed,
// but these are still listed first for readability.
// (No separate token declarations required -- the literals above are sufficient.)

fragment SYS_LETTER : [МТДНПАЯК] ; // М Т Д Н П А Я К
fragment QTY_LETTER : [XKNSHPGtxknshpg] ;
fragment OCT_DIGIT  : [0-7] ;
fragment DIGITS     : [0-9]+ ;

CODE : SYS_LETTER OCT_DIGIT QTY_LETTER OCT_DIGIT OCT_DIGIT OCT_DIGIT OCT_DIGIT ;

SETPOINTTYPE   : 'ПП' | 'АП' | 'ПС' | 'АС' ; // ПП АП ПС АС
SETPOINTACTION : 'ВОЗН' | 'СНЯТ' ;          // ВОЗН СНЯТ
REGDIR         : 'ПК-ВВЕРХ' | 'ПК-ВНИЗ' ; // ПК-ВВЕРХ ПК-ВНИЗ
SIGVAL         : '=0' | '=1' ;
DREGNUM        : DIGITS 'Д' ; // e.g. 135Д

// NUMBER requires a leading '-' or a ',' fractional part, so a bare digit run
// (e.g. a program number, or "26" in "ОЗР МЕНЕЕ 26") always lexes as INT instead
// -- without this, NUMBER's optional parts would tie-break ahead of INT on every
// plain integer, since it's declared first.
NUMBER     : '-' DIGITS (',' DIGITS)? | DIGITS ',' DIGITS ;
SIGNEDPCT  : ('+' | '-') DIGITS (',' DIGITS)? '%' ;
SLASH      : '/' ;
SUP2       : '²' ;
SUP3       : '³' ;
TIME       : DIGITS '.' DIGITS '.' DIGITS ;
INT        : DIGITS ;

// Catch-all uppercase word used for DREG free-text lines (e.g. НЕИСПРАВНОСТЬ),
// and permissive enough to also swallow malformed/non-canonical raw codes that
// appear in the source material but don't fit the strict CODE pattern above
// (documented in README.md's Notes -- the simulator project's own source material
// has at least one such inconsistency).
TEXT : [А-Я0-9A-Za-z][А-Я0-9A-Za-z\-]* ;

COMMENT : '#' ~[\r\n]* ;

WS  : [ \t]+ -> skip ;
EOL : [\r\n]+ -> skip ;
