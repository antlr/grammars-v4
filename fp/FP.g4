/*
 * FP grammar
 *
 * FP is the point-free, combinator-based functional language defined by
 * John Backus in his 1977 ACM Turing Award lecture "Can Programming Be
 * Liberated from the von Neumann Style? A Functional Style and Its Algebra
 * of Programs" (Communications of the ACM, 21(8), August 1978).
 *
 * Backus's original notation uses mathematical symbols that are awkward to
 * type and to lex reliably in plain ASCII source files (a small superscript
 * circle for composition, alpha/alpha-hook glyphs for apply-to-all, a right
 * arrow with a long shaft for condition, etc). This grammar instead uses the
 * ASCII transliterations documented in fp/README.md. See that file for the
 * full rationale and a side-by-side table against Backus's own notation.
 *
 * A program is a sequence of `def` function definitions and/or top-level
 * applications of a function expression to an object, each terminated by
 * a semicolon.
 */
grammar FP;

program
    : statement+ EOF
    ;

statement
    : definition
    | application
    ;

// def <name> = <funcExpr> ;
definition
    : DEF name=IDENT '=' funcExpr ';'
    ;

// <funcExpr> : <object> ;   -- apply a function expression to an object
application
    : funcExpr ':' object ';'
    ;

funcExpr
    : condExpr
    ;

// p -> f ; g      (condition: if p:x then f:x else g:x)
// Right-recursive so that  p1 -> f1 ; p2 -> f2 ; g  chains naturally.
condExpr
    : compExpr ('->' compExpr ';' condExpr)?
    ;

// f o g o h     (composition: apply h, then g, then f)
compExpr
    : formExpr ('o' formExpr)*
    ;

formExpr
    : construction
    | primaryFunc
    ;

// [f1, f2, ..., fn]   (construction)
construction
    : '[' funcExpr (',' funcExpr)* ']'
    ;

primaryFunc
    : IDENT                   # namedFunc
    | '~' object              # constantFunc
    | ALPHA formExpr          # applyToAll
    | '/' formExpr            # insertReduce
    | '(' funcExpr ')'        # parenFunc
    ;

object
    : atom
    | sequence
    ;

// <x1, x2, ..., xn>   (sequence object; <> is the empty sequence)
sequence
    : '<' (object (',' object)*)? '>'
    ;

atom
    : NUMBER
    | STRING
    | TRUE
    | FALSE
    | IDENT
    ;

DEF    : 'def';
ALPHA  : 'alpha';
TRUE   : 'T';
FALSE  : 'F';

IDENT
    : [a-zA-Z_] [a-zA-Z0-9_]*
    ;

NUMBER
    : '-'? [0-9]+ ('.' [0-9]+)?
    ;

STRING
    : '"' (~["\r\n])* '"'
    ;

COMMENT
    : '--' ~[\r\n]* -> skip
    ;

WS
    : [ \t\r\n]+ -> skip
    ;
