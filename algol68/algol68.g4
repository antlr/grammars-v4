// $antlr-format alignTrailingComments true, columnLimit 150, minEmptyLines 1, maxEmptyLinesToKeep 1, reflowComments false, useTab false
// $antlr-format allowShortRulesOnASingleLine false, allowShortBlocksOnASingleLine true, alignSemicolons hanging, alignColons hanging

grammar algol68;

options {
    caseInsensitive = true;
}

// Derived from the Revised Report on the Algorithmic Language ALGOL 68
// (van Wijngaarden et al., 1976). See README.md for the exact source links.
//
// ALGOL 68 source text can be written in several "stropping regimes" --
// bold words (begin, end, proc, mode, ...), point stropping (.begin,
// .end, ...), upper-case stropping (BEGIN, END, ...), or quote stropping
// ('begin', 'end', ...) -- which are different textual spellings of the
// exact same abstract program. This grammar implements only the bold-word
// regime (the most common, most readable form, and the one almost all
// surviving example programs and compilers use); it does not attempt to
// recognize the other stropping regimes. See README.md "Notes".
//
// This is a pragmatic subset grammar covering the core of the language:
// serial/collateral clauses, mode (type) declarations including united
// (union) modes and flexible/bound-pair array modes, procedure
// declarations and procedures as values, variable declarations and
// assignment, if/elif/else/fi, case/in/out/esac, for/from/by/to/while/
// do/od loops, and the usual arithmetic/relational/boolean operators.
// It does not implement operator-defining declarations (OP/PRIO), formal
// generic "mode parameters", or the full set of transput (I/O) procedures
// -- those are treated as ordinary procedure calls, which is sufficient
// to parse programs that use them (e.g. print, read, newline).

// ---------------------------------------------------------------------
// 1. Program
// ---------------------------------------------------------------------

program
    : enclosedClause EOF
    ;

// ---------------------------------------------------------------------
// 2. Enclosed clauses
// ---------------------------------------------------------------------

enclosedClause
    : closedClause
    | conditionalClause
    | caseClause
    | loopClause
    ;

// A closed clause is either begin...end or (...). Inside, units are
// either serial (separated by ';', sequential, value is the last unit's
// value) or collateral (separated by ',', notionally concurrent, used
// for building structures, arrays, and procedure-call argument lists).
closedClause
    : BEGIN serialClause END
    | LPAREN serialClause RPAREN
    ;

serialClause
    : unit ((SEMI | COMMA) unit)*
    ;

unit
    : declaration
    | label COLON unit
    | assignment
    | enclosedClause
    | expression
    | SKIP_
    | gotoStatement
    ;

label
    : Identifier
    ;

gotoStatement
    : (GOTO | GO TO) Identifier
    ;

// ---------------------------------------------------------------------
// 3. Conditional clause: if ... then ... elif ... then ... else ... fi
// ---------------------------------------------------------------------

conditionalClause
    : IF serialClause THEN serialClause (ELIF serialClause THEN serialClause)* (ELSE serialClause)? FI
    ;

// ---------------------------------------------------------------------
// 4. Case clause: case ... in ..., ... out ... esac
// ---------------------------------------------------------------------

caseClause
    : CASE serialClause IN unitList (OUT serialClause)? ESAC
    ;

unitList
    : unit (COMMA unit)*
    ;

// ---------------------------------------------------------------------
// 5. Loop clause: [for id] [from e] [by e] [to e] [while serial] do serial od
// ---------------------------------------------------------------------

loopClause
    : forPart? (WHILE serialClause)? DO serialClause OD
    ;

forPart
    : FOR Identifier fromPart? byPart? toPart?
    ;

fromPart
    : FROM expression
    ;

byPart
    : BY expression
    ;

toPart
    : TO expression
    ;

// ---------------------------------------------------------------------
// 6. Declarations
// ---------------------------------------------------------------------

declaration
    : modeDeclaration
    | variableDeclaration
    | procedureDeclaration
    ;

modeDeclaration
    : MODE modeDefinition (COMMA modeDefinition)*
    ;

modeDefinition
    : Identifier EQ mode_
    ;

mode_
    : primitiveMode
    | REF mode_
    | FLEX? LBRACKET boundList RBRACKET mode_
    | STRUCT LPAREN fieldList RPAREN
    | UNION LPAREN mode_ (COMMA mode_)* RPAREN
    | PROC (LPAREN modeList? RPAREN)? mode_?
    | Identifier
    ;

primitiveMode
    : INT
    | REAL
    | BOOL
    | CHAR
    | STRING
    | COMPLEX
    | BITS
    | BYTES
    | FILE
    | VOID
    ;

boundList
    : bound (COMMA bound)*
    ;

bound
    : expression (COLON expression)?
    ;

fieldList
    : fieldDeclaration (COMMA fieldDeclaration)*
    ;

fieldDeclaration
    : mode_ identifierList
    ;

modeList
    : mode_ (COMMA mode_)*
    ;

identifierList
    : Identifier (COMMA Identifier)*
    ;

variableDeclaration
    : mode_ identifierInitList
    ;

identifierInitList
    : identifierInit (COMMA identifierInit)*
    ;

// ALGOL 68 uses "=" for an identity declaration (binding a constant, which
// is also the idiomatic way to bind a routine denotation to a name, e.g.
// "proc (int) int sq = (int n) int: n * n;") and ":=" for a variable
// declaration's initial value; this grammar does not distinguish their
// differing mutability semantics and accepts either for either mode.
identifierInit
    : Identifier ((ASSIGN | EQ) unit)?
    ;

// A procedure declaration binds an identifier to a routine text, which
// makes the procedure a first-class value that can also be used as the
// right-hand side of an ordinary (proc-moded) variable declaration --
// "procedures as values" is handled uniformly by routineText appearing
// wherever expression/unit can appear, not by a special case here.
procedureDeclaration
    : PROC Identifier EQ routineText
    ;

routineText
    : (LPAREN formalParameterList? RPAREN)? mode_? COLON unit
    ;

formalParameterList
    : formalParameter (COMMA formalParameter)*
    ;

formalParameter
    : mode_ Identifier
    ;

// ---------------------------------------------------------------------
// 7. Assignment
// ---------------------------------------------------------------------

assignment
    : name ASSIGN unit
    ;

name
    : Identifier
    | name LBRACKET sliceList RBRACKET
    | name OF Identifier
    ;

sliceList
    : expression (COMMA expression)*
    ;

// ---------------------------------------------------------------------
// 8. Expressions
// ---------------------------------------------------------------------

expression
    : logicalOrExpr
    ;

logicalOrExpr
    : logicalAndExpr (OR logicalAndExpr)*
    ;

logicalAndExpr
    : equalityExpr (AND equalityExpr)*
    ;

equalityExpr
    : relationalExpr ((EQ | NE) relationalExpr)*
    ;

relationalExpr
    : additiveExpr ((LT | LE | GT | GE) additiveExpr)*
    ;

additiveExpr
    : multiplicativeExpr ((PLUS | MINUS) multiplicativeExpr)*
    ;

multiplicativeExpr
    : powerExpr ((STAR | SLASH | OVER | MOD) powerExpr)*
    ;

powerExpr
    : unaryExpr (UPARROW unaryExpr)?
    ;

unaryExpr
    : (PLUS | MINUS | NOT) unaryExpr
    | primary
    ;

primary
    : literal
    | call
    | generator
    | name
    | LPAREN expression RPAREN
    | enclosedClause
    | routineText
    ;

call
    : Identifier LPAREN argumentList? RPAREN
    ;

argumentList
    : unit (COMMA unit)*
    ;

// heap/loc generator, e.g. "heap int" or "loc [1:10] real"
generator
    : (HEAP | LOC) mode_
    ;

literal
    : IntDenotation
    | RealDenotation
    | BoolDenotation
    | CharDenotation
    | StringDenotation
    | NIL
    ;

// ---------------------------------------------------------------------
// 9. Lexer: bold-word reserved words (declared before Identifier so the
// usual maximal-munch / declaration-order lexer tie-break prefers the
// keyword spelling over a same-text identifier).
// ---------------------------------------------------------------------

BEGIN     : 'begin';
END       : 'end';
IF        : 'if';
THEN      : 'then';
ELIF      : 'elif';
ELSE      : 'else';
FI        : 'fi';
CASE      : 'case';
IN        : 'in';
OUT       : 'out';
ESAC      : 'esac';
FOR       : 'for';
FROM      : 'from';
BY        : 'by';
TO        : 'to';
WHILE     : 'while';
DO        : 'do';
OD        : 'od';
GOTO      : 'goto';
GO        : 'go';
SKIP_      : 'skip';
MODE      : 'mode';
PROC      : 'proc';
REF       : 'ref';
FLEX      : 'flex';
STRUCT    : 'struct';
UNION     : 'union';
OF        : 'of';
HEAP      : 'heap';
LOC       : 'loc';
NIL       : 'nil';
INT       : 'int';
REAL      : 'real';
BOOL      : 'bool';
CHAR      : 'char';
STRING    : 'string';
COMPLEX   : 'compl';
BITS      : 'bits';
BYTES     : 'bytes';
FILE      : 'file';
VOID      : 'void';
OVER      : 'over';
MOD       : 'mod';
AND       : 'and' | '&';
OR        : 'or' | '|';
NOT       : 'not' | '~';

// Punctuation / operator symbols.
ASSIGN   : ':=';
EQ       : '=';
NE       : '/=' | '~=';
LE       : '<=';
GE       : '>=';
LT       : '<';
GT       : '>';
PLUS     : '+';
MINUS    : '-';
STAR     : '*';
SLASH    : '/';
UPARROW  : '**' | '^';
LPAREN   : '(';
RPAREN   : ')';
LBRACKET : '[';
RBRACKET : ']';
COMMA    : ',';
SEMI     : ';';
COLON    : ':';

BoolDenotation
    : 'true'
    | 'false'
    ;

fragment Digit
    : [0-9]
    ;

IntDenotation
    : Digit+
    ;

RealDenotation
    : Digit+ '.' Digit+ ('e' [+-]? Digit+)?
    | Digit+ 'e' [+-]? Digit+
    ;

CharDenotation
    : '\'' . '\''
    ;

StringDenotation
    : '"' (~["\\] | '\\' .)* '"'
    ;

// Identifiers are lower-case letters, digits, and the "point" character
// used in ALGOL 68 to glue multi-word identifier names (e.g. "next.item");
// since the whole grammar is case-insensitive the same rule also accepts
// upper-case spellings.
Identifier
    : [a-z] [a-z0-9.]*
    ;

// ALGOL 68 supports the bold-word comment pair "co ... co", usually
// spelled out in full as "comment ... comment" to avoid clashing with an
// identifier that merely starts with "co" (e.g. "count"); only the
// unambiguous long spelling is implemented here, plus the symbol pair
// "# ... #". See README.md "Notes".
Comment
    : 'comment' .*? 'comment' -> channel(HIDDEN)
    ;

HashComment
    : '#' .*? '#' -> channel(HIDDEN)
    ;

WS
    : [ \t\r\n]+ -> channel(HIDDEN)
    ;
