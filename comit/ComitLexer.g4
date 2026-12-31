/*
BSD License

COMIT grammar for ANTLR4.

COMIT is the pattern-matching / string-rewriting language designed by
Victor H. Yngve at MIT for mechanical translation and other symbolic
(non-numerical) computation, first described in "A Programming Language
for Mechanical Translation," Mechanical Translation, vol. 5, no. 1
(July 1958), pp. 25-41, and again, more briefly, in "The COMIT system for
mechanical translation" (IFIP/UNESCO, Paris, 1959). COMIT predates and
directly influenced SNOBOL. See ../README.md for sourcing notes and the
scope limitations of this grammar.

A COMIT rule has five sections -- name, left half, right half, routing,
go-to -- written as:

    name left-half = right-half // routing go-to

one rule per source line (COMIT's own punched-card format allowed a rule
to be hyphenated across cards; this grammar does not model that). The
workspace holds a sequence of constituents separated by "+"; a
constituent is a symbol, optionally followed by "/" and one or more
subscripts. "$1" matches any single constituent, a bare "$" matches any
run of zero or more constituents, and a plain number in the left half
re-matches a constituent already found earlier in the same left half; on
the right half, numbers re-order/re-insert the constituents the left
half found, by position.
*/

lexer grammar ComitLexer;

DSLASH  : '//' ;
EQ      : '=' ;
PLUS    : '+' ;
SLASH   : '/' ;
COMMA   : ',' ;
HYPHEN  : '-' ;
DOLLAR  : '$' ;
DOT     : '.' ;

// An asterisk followed by one punctuation character is COMIT's escape
// convention for writing that character literally as (part of) a symbol
// in the workspace, e.g. *( *) *+ *. -- see Fig. 12 of the 1958 paper.
ESC     : '*' [()+./\-*] ;

STAR    : '*' ;

NUMBER  : [0-9]+ ;

// A COMIT name/symbol: letters, digits, and medial '.' or '-' (never as
// the first or last character), per the 1958 paper's "Name section" and
// "General" conventions.
NAME    : [A-Za-z] ( [A-Za-z0-9] | '.' [A-Za-z0-9] | '-' [A-Za-z0-9] )* ;

// Comments, enclosed in parentheses, may be freely placed within a rule
// (including across source lines, for this grammar's purposes) and are
// ignored by the computer.
COMMENT : '(' ~[()]* ')' -> skip ;

WS      : [ \t]+ -> skip ;

EOL     : [\r\n]+ ;
