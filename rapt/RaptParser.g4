/*
BSD License

Parser grammar for RAPT. See RaptLexer.g4 for background and sourcing
caveats, and README.md for the full account of what this grammar covers
and why.

A RAPT program is a sequence of statements, one per line: spatial-
relationship statements of the form

    RELATION-NAME / feature OF body, feature OF body [, ...]

(AGAINST, FITS, LIN relate features of two or more bodies; FIX is the
identity relation used when a body does not move, and takes a bare body
name rather than a feature) and action statements of the form

    MOVE / body [, PARLEL, feature OF body [, distance]]

Entry rule: program
*/

parser grammar RaptParser;

options {
    tokenVocab = RaptLexer;
}

program
    : statement+ EOF
    ;

statement
    : relationStatement
    | actionStatement
    ;

// ---------------------------------------------------------------------------
// Spatial-relationship statements
// ---------------------------------------------------------------------------

relationStatement
    : relationName SLASH operand (COMMA operand)*
    ;

relationName
    : AGAINST
    | FITS
    | FIX
    | LIN
    ;

// An operand is normally "feature OF body" (AGAINST, FITS, LIN); FIX, the
// identity relation, takes a bare body name since it has no variables.
operand
    : featureRef
    | bodyName = ID
    ;

featureRef
    : feature = ID OF body = ID
    ;

// ---------------------------------------------------------------------------
// Action statements
// ---------------------------------------------------------------------------

actionStatement
    : MOVE SLASH body = ID (COMMA PARLEL COMMA featureRef (COMMA distance = NUMBER)?)?
    ;
