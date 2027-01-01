// $antlr-format alignTrailingComments true, columnLimit 150, minEmptyLines 1, maxEmptyLinesToKeep 1, reflowComments false, useTab false
// $antlr-format allowShortRulesOnASingleLine false, allowShortBlocksOnASingleLine true, alignSemicolons hanging, alignColons hanging

// Concrete-syntax reconstruction of "reference ISWIM" as sketched (mostly
// by example, not full BNF) in Landin's 1966 "The Next 700 Programming
// Languages." See README.md Notes for exactly which rule corresponds to
// which part of the paper, and which parts had to be reasonably inferred
// because the paper never committed to a complete, implementable syntax.
parser grammar IswimParser;

options {
    tokenVocab = IswimLexer;
}

// "amessage" (Section 5): either a demand ("Print ...") or a definition
// ("Def ..."), per the paper's own worked examples.
program
    : message+ EOF
    ;

message
    : PRINT rhs NEWLINE? # printMessage
    | DEF def NEWLINE?   # defMessage
    ;

// "adef" (Section 5): standard / functionform / circular (rec) /
// simultaneous (and) / beet (where), e.g.:
//   x = a+2b
//   f(x) = x(x+1)
//   rec f(n) = (n=0) -> 1; n*f(n-1)
//   x = a+2b and y = 2a-b
//   f(y) = x(x+y) where x = a+2b
// A simultaneous group written one definition per line, laid out under
// a column instead of joined with explicit 'and', is accepted too (see
// defBody) -- that layout-instead-of-punctuation substitution is exactly
// what the offside rule (Section 3) licenses.
def
    : defHead (AND defHead)* (WHERE defBody)?
    ;

defHead
    : REC? lhs EQ rhs
    ;

// "lhs"/"definee" (Section 5, "abe"): a plain name, a function head
// f(x1,...,xn), or a bracketed destructuring tuple such as
// "(x, (y, z), w)" -- the paper's Group 1 rule (D'') gives
// "(x,...,z) = M" as a definition form, with "(x, (y, z), w" shown as an
// example of a (nested) abe-list.
lhs
    : IDENTIFIER (LPAREN paramList? RPAREN)? # funcLhs
    | LPAREN lhsList RPAREN                  # tupleLhs
    ;

paramList
    : IDENTIFIER (COMMA IDENTIFIER)*
    ;

lhsList
    : lhsItem (COMMA lhsItem)*
    ;

lhsItem
    : IDENTIFIER         # simpleLhsItem
    | LPAREN lhsList RPAREN # nestedLhsItem
    ;

// A "where" block written by layout (the offside rule) instead of with
// explicit 'and'/punctuation: each definition at the same indentation
// forms one simultaneous group, the way Haskell's where/let blocks
// (which are directly descended from this rule) work.
defBody
    : def
    | NEWLINE INDENT def (NEWLINE def)* NEWLINE? DEDENT
    ;

// "aexp" (Section 5): simple (identifier/number), combination (function
// application and infixed operators), conditional (one- or two-armed),
// beet (where-expression) and the 'let' abbreviation for it (Section 2).
aexp
    : LPAREN rhs RPAREN                # parenExpr
    | aexp LPAREN argList? RPAREN      # application
    | aexp op = (STAR | SLASH) aexp    # mulDiv
    | aexp op = (PLUS | MINUS) aexp    # addSub
    | aexp op = (LT | GT | LE | GE | EQ | NE) aexp # compare
    | aexp ARROW aexp (SEMI aexp)?     # conditional
    | LET def SEMI aexp                # letExpr
    | aexp WHERE defBody               # whereExpr
    | IDENTIFIER                       # idExpr
    | NUMBER                           # numberExpr
    ;

argList
    : aexp (COMMA aexp)*
    ;

// "listing" (Section 5, "an aexp-list"): a comma-separated sequence used
// directly as the body of a demand or definition, e.g. "a+b, c+d, e+f".
rhs
    : aexp (COMMA aexp)*
    ;
