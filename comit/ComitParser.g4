/*
BSD License

Parser grammar for COMIT. See ComitLexer.g4 for background and sourcing
notes.

Entry rule: program
*/

parser grammar ComitParser;

options {
    tokenVocab = ComitLexer;
}

program
    : EOL* rule_ (EOL+ rule_)* EOL* EOF
    ;

// A rule's name section: an ordinary rule name, an asterisk for a rule
// that is never referred to by name (so it is run only by automatic
// transfer of control), or a hyphen followed by a name for the first
// rule of a look-up list. (COMIT also allows a second, subrule name in
// the name section of a rule with several subrules; this grammar does
// not attempt to disambiguate that from the start of the left half --
// see README.md Notes.)
ruleHeader
    : STAR
    | HYPHEN NAME
    | NAME
    ;

// The left half: constituents to search for in the workspace, separated
// by "+".
leftHalf
    : constituent (PLUS constituent)*
    ;

rightHalfSection
    : EQ rightHalf?
    ;

// The right half: constituents (new symbols, or numbers referring back
// to constituents found by the left half) that replace what was found,
// separated by "+".
rightHalf
    : constituent (PLUS constituent)*
    ;

constituent
    : DOLLAR NUMBER subscripts?    // a definite dollar sign, e.g. $4
    | DOLLAR                       // an indefinite dollar sign
    | NUMBER subscripts?           // reference to an already-numbered constituent
    | ESC subscripts?              // an escaped literal punctuation character
    | HYPHEN                       // a hyphen, standing for the space character
    | NAME subscripts?
    ;

subscripts
    : SLASH subscript (COMMA subscript)*
    ;

// A subscript is either numerical (a period, optional greater-/less-than
// or increment/decrement marker, and an integer) or logical (a name,
// optional values, and an optional carried-over-from reference).
subscript
    : HYPHEN? DOT (NAME | NUMBER) (STAR carryRef)?
    | HYPHEN? STAR? NAME value* (STAR carryRef)?
    ;

value
    : NAME
    ;

carryRef
    : NUMBER
    | NAME
    | DOLLAR
    ;

// The routing section: dispatcher entries, input/output abbreviations
// (*RAA2, *WSM3 5, ...), and the list-lookup/compress/expand
// abbreviations *L, *K, *E.
routingSection
    : DSLASH routingEntry (COMMA routingEntry)*
    ;

routingEntry
    : STAR NAME NUMBER*
    | HYPHEN? NAME NAME*
    ;

// The go-to: the name of the next rule or list to execute, or an
// asterisk for "the next rule in sequence."
goTo
    : STAR
    | NAME
    ;

rule_
    : ruleHeader leftHalf? rightHalfSection? routingSection? goTo
    ;
