lexer grammar Pop1Lexer;

// POP-1 (1966) is Robin Popplestone and Rod Burstall's original "Package for
// Online Programming", the Edinburgh-era successor to their earlier Leeds/
// Bradford language COWSEL (COntrolled Working SpacE Language). This grammar
// is built from the worked "member" example given in Popplestone's 1999
// essay "The Early Development of POP" (see README.md / docs/ for the
// source), specifically the clearer "Zebra Cowsel" form of that example in
// which COWSEL's original single-letter keywords (*F, *L, *D, *Q, ...) have
// been replaced by underlined reserved words -- the form the essay says is,
// in all but name, POP-1 as it existed at Edinburgh:
//
//   function member lambda x y
//   comment Is x a member of list y;
//   define
//        y atom then *0 end
//        y hd x equal then *1 end
//        y tl -> y repeat
//   up
//
// POP-1 is a reverse-Polish (stack-based) language: identifiers are pushed
// onto, or applied against, an operand stack, and whether a given
// identifier denotes a function application or a plain variable push is
// not distinguished by syntax at all (unlike POP-2/POP-11's later
// "foo(x)" call syntax) -- it depends purely on the run-time properties of
// the identifier. This grammar therefore treats ordinary identifiers (the
// built-in list operators HD, TL, CONS, TOHD, TOTL, EQUAL, +, -, SP, NL,
// REP, SELA, SELB among them) uniformly, and only hard-codes the handful of
// reserved words that really do have special syntax: FUNCTION/LAMBDA
// (function definition header), DEFINE/UP (function body delimiters),
// THEN/END (conditional), REPEAT (tail-iteration back to the start of the
// body), and the assignment arrow "->".
//
// The essay also describes a later, item-based macro ("REVPOL") that Rod
// Burstall grafted onto POP-1 to let users write conventional bracketed,
// infixed expressions such as
//   << (1+2), a*b, f(g(1,2)), << a,(b+c)>>,"ab">>
// (the direct ancestor of POP-11's "[% ... %]" list-expression syntax).
// This grammar models that macro's surface syntax as a "list literal" that
// may appear wherever an ordinary RPN item may.

FUNCTION: 'function';
LAMBDA: 'lambda';
DEFINE: 'define';
THEN: 'then';
END: 'end';
REPEAT: 'repeat';
UP: 'up';

// "comment", as in COWSEL/POP-1, runs from the keyword up to and including
// the next semicolon and is discarded, matching the Zebra Cowsel example's
// own "comment Is x a member of list y;".
COMMENT: 'comment' ~[;]* ';' -> skip;

IDENTIFIER: [A-Za-z] [A-Za-z0-9]*;

// A quoted literal, e.g. "*0" / "*1" in the member example: COWSEL's
// original quote keyword *Q followed by a numeral, contracted in the Zebra
// Cowsel form to a single leading asterisk.
QUOTED_LIT: '*' [0-9]+;

INT_LIT: [0-9]+;

STRING_LIT: '"' ~["\r\n]* '"';

ARROW: '->';
LLIST: '<<';
RLIST: '>>';
LPAREN: '(';
RPAREN: ')';
PLUS: '+';
MINUS: '-';
STAR: '*';
SLASH: '/';
COMMA: ',';

WS: [ \t\r\n\f]+ -> skip;
