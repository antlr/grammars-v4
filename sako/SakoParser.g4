/*
BSD License

Parser grammar for SAKO. See SakoLexer.g4 for background and sourcing.

Entry rule: program
*/

parser grammar SakoParser;

options {
    tokenVocab = SakoLexer;
}

program
    : header topLevelItem* koniecStmt dataSection? EOF
    ;

// ---------------------------------------------------------------------------
// Header ("czołówka") - fixed boilerplate that precedes every SAKO program.
// ---------------------------------------------------------------------------

header
    : wyjscieDecl problemDecl niwelujDecl? TRANSLACJA
    ;

wyjscieDecl
    : WYJSCIE COLON NUMBER EQ IDENTIFIER LPAREN IDENTIFIER (COMMA IDENTIFIER)* RPAREN SEMI
    ;

// PROBLEM:SAKO,PROGRAM. or PROBLEM:SAKO,PROGRAM.PROGRAM. (repeat the whole
// program that many extra times).
problemDecl
    : PROBLEM COLON SAKO COMMA PROGRAM (DOT PROGRAM)* DOT
    ;

niwelujDecl
    : NIWELUJ NADMIARY COLON TAK
    ;

// ---------------------------------------------------------------------------
// Top level: ordinary statements, chapter markers, and subprogram
// definitions can all appear between the header and the final KONIEC.
// ---------------------------------------------------------------------------

topLevelItem
    : rozdzialStmt
    | subprogramDef
    | labeledStatement
    ;

rozdzialStmt
    : ROZDZIAL COLON NUMBER
    ;

subprogramDef
    : PODPROGRAM COLON subprogramHeader labeledStatement* WROC
    ;

subprogramHeader
    : (LPAREN resultItem (COMMA resultItem)* RPAREN EQ)? IDENTIFIER LPAREN paramList? RPAREN
    ;

resultItem
    : STAR? IDENTIFIER
    ;

paramList
    : param (COMMA param)*
    ;

param
    : STAR? IDENTIFIER (LPAREN RPAREN)?
    ;

// ---------------------------------------------------------------------------
// Statements
// ---------------------------------------------------------------------------

labeledStatement
    : label? statement
    ;

// A plain numeric label, "1)", or an asterisk label, "*)"/"**)", marking a
// POWTORZ (loop) re-entry point.
label
    : NUMBER RPAREN
    | STAR+ RPAREN
    ;

statement
    : assignStmt
    | czytajBebnaStmt
    | czytajStmt
    | piszBebenStmt
    | drukujStmt
    | tekstStmt
    | liniaStmt
    | spacjaStmt
    | gdyStmt
    | skoczStmt
    | idzDoRozdzialuStmt
    | powtorzStmt
    | blokStmt
    | strukturaStmt
    | calkowiteStmt
    | podstawStmt
    | stopStmt
    ;

assignStmt
    : lvalue EQ expr
    ;

lvalue
    : IDENTIFIER (LPAREN (expr (COMMA expr)?)? RPAREN)?
    | LPAREN lvalueItem (COMMA lvalueItem)* RPAREN
    ;

lvalueItem
    : STAR? IDENTIFIER
    ;

czytajStmt
    : CZYTAJ COLON readItem (COMMA readItem)*
    ;

czytajBebnaStmt
    : CZYTAJ Z BEBNA OD NUMBER COLON readItem (COMMA readItem)*
    ;

piszBebenStmt
    : PISZ NA BEBEN OD NUMBER COLON readItem (COMMA readItem)*
    ;

readItem
    : STAR? IDENTIFIER
    ;

drukujStmt
    : DRUKUJ LPAREN drukFormat RPAREN COLON idList
    ;

// (w.d), (w) for an integer variable, or (w.d,s) for a minimum-significant-
// digits form.
drukFormat
    : NUMBER (DOT NUMBER (COMMA NUMBER)?)?
    ;

idList
    : idListItem (COMMA idListItem)*
    ;

idListItem
    : IDENTIFIER (LPAREN expr (COMMA expr)? RPAREN)?
    ;

tekstStmt
    : TEKST_LINE
    ;

liniaStmt
    : LINIA NUMBER
    ;

spacjaStmt
    : SPACJA NUMBER
    ;

gdyStmt
    : GDY expr compOp expr COLON target COMMA INACZEJ target
    ;

compOp
    : GT
    | EQ
    ;

target
    : NUMBER
    | NASTEPNY
    ;

skoczStmt
    : SKOCZ DO NUMBER
    ;

idzDoRozdzialuStmt
    : IDZ DO ROZDZIALU COLON NUMBER
    ;

// POWTORZ : I = <start> ( <step> ) <end>
powtorzStmt
    : POWTORZ COLON IDENTIFIER EQ expr LPAREN expr RPAREN expr
    ;

blokStmt
    : BLOK LPAREN NUMBER (COMMA NUMBER)? RPAREN COLON idList
    ;

strukturaStmt
    : STRUKTURA LPAREN strukturaDim (COMMA strukturaDim)? RPAREN COLON idList
    ;

strukturaDim
    : NUMBER
    | IDENTIFIER
    ;

calkowiteStmt
    : CALKOWITE COLON idList
    ;

podstawStmt
    : PODSTAW COLON IDENTIFIER LPAREN callArgList? RPAREN
    ;

stopStmt
    : STOP NASTEPNY
    ;

koniecStmt
    : KONIEC COLON NUMBER
    ;

// ---------------------------------------------------------------------------
// Expressions
//
// Variable reference, indexed variable (one or two subscripts), and every
// kind of function/subprogram call (standard functions like PWK/SIN, a
// user subprogram, a zero-arg function reference such as G() passed as an
// argument, and a subprogram call whose arguments mix plain values with
// block arguments marked with a leading '*') are all the same shape at the
// lexical level - IDENTIFIER '(' ... ')' - so they are unified into one
// rule rather than split into lookalike alternatives that ANTLR cannot
// otherwise tell apart.
// ---------------------------------------------------------------------------

expr
    : MINUS expr                           # unaryMinus
    | expr op=(MUL | DIV) expr             # mulDiv
    | expr op=(PLUS | MINUS) expr          # addSub
    | LPAREN expr RPAREN                   # parenExpr
    | IDENTIFIER LPAREN callArgList? RPAREN # callOrIndex
    | IDENTIFIER                           # varRef
    | NUMBER                               # numberLit
    ;

callArgList
    : callArg (COMMA callArg)*
    ;

// DOT alone stands for an omitted argument in a PODSTAW partial binding.
callArg
    : DOT
    | STAR IDENTIFIER
    | expr
    ;

// ---------------------------------------------------------------------------
// DANE: - the data section, read by CZYTAJ statements. Each line is either
// a named value ("A=1."), a bare value consumed in order, or a '*'
// terminating a numbered block of values (see BLOK/STRUKTURA + CZYTAJ *A).
// ---------------------------------------------------------------------------

dataSection
    : DANE COLON dataLine+
    ;

dataLine
    : (IDENTIFIER EQ)? signedNumber DOT?
    | STAR
    ;

signedNumber
    : MINUS? NUMBER
    ;
