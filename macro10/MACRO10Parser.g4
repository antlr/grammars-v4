parser grammar MACRO10Parser;

options {
    tokenVocab = MACRO10Lexer;
}

// A program is a sequence of newline-separated statements (section 1.1:
// "each statement is normally written on a single line and terminated by a
// carriage return-line feed sequence"). A completely blank line is simply
// an empty statement.
program: NEWLINE* (statement (NEWLINE+ statement)*)? NEWLINE* EOF;

statement: label? statementBody?;

label: SYMBOL (COLON | COLONCOLON) BANG?;

statementBody
    : directAssignment
    | titleStatement
    | subttlStatement
    | relocStatement
    | locStatement
    | phaseStatement
    | dephaseStatement
    | hisegStatement
    | twosegStatement
    | radixStatement
    | decStatement
    | octStatement
    | radix50Statement
    | expStatement
    | zStatement
    | byteStatement
    | pointStatement
    | iowdStatement
    | xwdStatement
    | textStatement
    | reserveStatement
    | integerStatement
    | arrayStatement
    | varStatement
    | blockStatement
    | endStatement
    | litStatement
    | prgendStatement
    | pass2Statement
    | purgeStatement
    | xpungeStatement
    | suppressStatement
    | asuppressStatement
    | mlonStatement
    | mloffStatement
    | conditionalStatement
    | repeatStatement
    | opdefStatement
    | synStatement
    | defineStatement
    | irpStatement
    | irpcStatement
    | stopiStatement
    | universalStatement
    | searchStatement
    | linkStatement
    | genericStatement
    | dataStatement
    ;

// --- Direct assignment (section 1.7.1, 1.7.3, 1.7.2 ":=:"/"==:") --------

directAssignment: SYMBOL (EQEQCOLON | EQCOLON | EQEQ | EQ) expr;

// --- Simple naming/addressing pseudo-ops (section 2.1-2.3) --------------

// TITLE/SUBTTL arguments are documented as free text up to 60/40
// characters; this grammar models them as a single SYMBOL token, which
// covers an identifier-shaped program name but not a subtitle containing
// spaces or punctuation outside the Radix-50 set - see the README.
titleStatement: TITLE SYMBOL;
subttlStatement: SUBTTL SYMBOL;
relocStatement: RELOC expr?;
locStatement: LOC expr?;
phaseStatement: PHASE expr;
dephaseStatement: DEPHASE;
hisegStatement: HISEG expr?;
twosegStatement: TWOSEG expr?;

// --- Entering data (section 2.4-2.5) -------------------------------------

radixStatement: RADIX expr;
decStatement: DEC expr (COMMA expr)*;
octStatement: OCT expr (COMMA expr)*;
radix50Statement: (RADIX50 | SQUOZE) expr COMMA expr;
expStatement: EXP expr (COMMA expr)*;
zStatement: Z (expr (COMMA expr?)*)?;

byteStatement: BYTE LPAREN expr RPAREN byteItem*;
byteItem: COMMA? (LPAREN expr RPAREN | expr);

pointStatement: POINT expr COMMA expr (COMMA expr)?;
iowdStatement: IOWD expr COMMA expr;
xwdStatement: XWD expr COMMA expr;

textStatement: (ASCII | ASCIZ | SIXBIT) (TEXT_SLASH | TEXT_QUOTE | TEXT_APOS);

// A symbol suffixed with '#' reserves a single location (section 2.5.6.1);
// INTEGER/ARRAY/BLOCK reserve one or more locations under a name.
reserveStatement: INTEGER SYMBOL (COMMA SYMBOL)*;
integerStatement: INTEGER SYMBOL (COMMA SYMBOL)*;
arrayStatement: ARRAY SYMBOL LBRACK expr RBRACK;
varStatement: VAR;
blockStatement: BLOCK expr;
endStatement: END expr?;
litStatement: LIT;
prgendStatement: PRGEND;
pass2Statement: PASS2;
purgeStatement: PURGE SYMBOL (COMMA SYMBOL)*;
xpungeStatement: XPUNGE;

suppressStatement: SUPPRESS SYMBOL (COMMA SYMBOL)*;
asuppressStatement: ASUPPRESS SYMBOL (COMMA SYMBOL)*;
mlonStatement: MLON;
mloffStatement: MLOFF;

// --- Conditional assembly (section 2.7) ---------------------------------

conditionalStatement
    : simpleIfOp expr COMMA NEWLINE* block
    | (IF1 | IF2) COMMA NEWLINE* block
    | (IFDEF | IFNDEF) SYMBOL COMMA NEWLINE* block
    | (IFIDN | IFDIF) charArg charArg COMMA NEWLINE* block
    | (IFB | IFNB) charArg COMMA NEWLINE* block
    ;

simpleIfOp: IFE | IFG | IFGE | IFL | IFLE | IFN;

// IFIDN/IFDIF/IFB/IFNB compare raw character text, not parsed code, so its
// angle-bracketed form is matched as an opaque, bracket-balanced run of
// tokens rather than as nested statements.
charArg: rawBracketed | TEXT_SLASH | TEXT_QUOTE | TEXT_APOS;

rawBracketed: LANGLE rawBracketedContent* RANGLE;
rawBracketedContent: rawBracketed | ~(LANGLE | RANGLE);

// --- Assembler control statements (section 2.8) --------------------------

repeatStatement: REPEAT expr COMMA NEWLINE* block;

opdefStatement: OPDEF SYMBOL literal;

synStatement: SYN SYMBOL COMMA SYMBOL;

// --- Multi-file assembly (section 2.9) -----------------------------------

universalStatement: UNIVERSAL SYMBOL;
searchStatement: SEARCH SYMBOL (COMMA SYMBOL)*;

// --- Linking subroutines (section 2.5.15) --------------------------------

linkStatement: (EXTERN | INTERN | ENTRY) SYMBOL (COMMA SYMBOL)*;

// --- Macros (Chapter 3) ---------------------------------------------------

// A dummy argument spelled with a leading '%' (a "created symbol", section
// 3.4) is just an ordinary SYMBOL token here, since '%' is already one of
// the legal Radix-50 symbol-constituent characters (see the lexer).
defineStatement: DEFINE SYMBOL (LPAREN paramList? RPAREN)? COMMA? NEWLINE* block;

paramList: param (COMMA param)*;

// A parameter's name may be omitted when only its default value needs to
// change, matching it positionally to the corresponding parameter of an
// earlier definition of the same macro (section 3.6's own example,
// "DEFINE FOO (A,B<222>, <<333>>)", gives no name at all for the third
// parameter).
param: SYMBOL? (LANGLE defaultValueContent* RANGLE)?;

defaultValueContent: rawBracketed | ~(LANGLE | RANGLE);

irpStatement: IRP SYMBOL NEWLINE* block;
irpcStatement: IRPC SYMBOL NEWLINE* block;
stopiStatement: STOPI;

// A bracketed block of statements, used for REPEAT/IF*/IRP/IRPC/DEFINE
// bodies (section 1.10's "literal", used the same way, is modeled
// separately below since it is also usable as an ordinary expression
// operand).
block: LANGLE blockStatementList? RANGLE;
blockStatementList: statement (NEWLINE+ statement)*;

// --- Any other statement: machine instructions, monitor (UUO) calls,
// OPDEF'd operators, and macro calls. ------------------------------------
// All of these share one syntactic shape - an operator followed by a
// comma-separated operand list - so this grammar does not try to
// enumerate the PDP-10 instruction set, monitor calls, or user-defined
// operators/macros as distinct keywords; see the README.

// A trailing comma with nothing after it (e.g. "PUSHJ P,") is a documented
// shape (section 1.2.1's accumulator-comma convention applied with the
// address operand omitted), so the operand after a comma is itself
// optional.
genericStatement: SYMBOL (operand (COMMA operand?)*)?;

// A statement with no operator at all - plain data entered under the
// prevailing radix (section 2.4.2), e.g. "LAB: 456+A+B*C+D".
dataStatement: expr (COMMA expr?)*;

// The parenthesized index-register suffix normally follows an address
// expression and holds one expression (section 1.9.3's note that the
// enclosed expression is then interpreted directly as a 36-bit word with
// its halves exchanged, e.g. "MOVSI AC,(1.0)", also covers the case where
// it appears alone). A comma-separated list is allowed too: since a macro
// called with parenthesized arguments (section 3.2) is written exactly
// like an indexed address, and this grammar does not try to tell the two
// apart (that distinction is a symbol-table lookup in the real
// assembler, not a syntactic one), e.g. "MOVEI X,L(FIRST,LAST)" calling
// a two-argument macro L through what looks like an index suffix.
operand: AT? (expr (LPAREN exprList RPAREN)? | LPAREN exprList RPAREN);

exprList: expr (COMMA expr)*;

// --- Expressions -----------------------------------------------------------
// Precedence (loosest to tightest), taken directly from section 1.6.2's
// "Order of Expression Evaluation" list, which is given highest-precedence
// first: unary sign and radix qualifiers bind tightest, then the shift
// operators, then the logical operators (& and !), then multiply/divide,
// and finally add/subtract, loosest of all.

expr: additiveExpr;

additiveExpr: multiplicativeExpr ((PLUS | MINUS) multiplicativeExpr)*;

multiplicativeExpr: logicalExpr ((STAR | SLASH) logicalExpr)*;

logicalExpr: shiftExpr ((AMP | BANG) shiftExpr)*;

// The radix qualifiers bind tighter than the "B" shift operator but looser
// than a leading unary sign (section 1.8.2's order of evaluation). The "B"
// shift operator itself is glued to the number immediately to its left
// (NUM_B, see the lexer) and optionally followed by a plain bit-position
// number; if the bit position is omitted, bit 35 is assumed (section
// 1.8.4). This grammar only supports that glued-digit left operand for the
// "B" shift, not a bracketed-expression left operand followed by a bare
// "B" (e.g. "<MARK+SIGN>B<PT-XXV>") - see the README.
shiftExpr
    : qualifier? sign? BACKSLASH? NUM_B term?
    | qualifier? sign? BACKSLASH? term
    ;

qualifier: CARET_D | CARET_O | CARET_B | CARET_F | CARET_L;
sign: PLUS | MINUS;

term: primary;

primary
    : NUMBER
    | NUM_K
    | NUM_M
    | NUM_G
    | REAL
    | TEXT_QUOTE
    | TEXT_APOS
    | SYMBOL
    | leftShift
    | literal
    | LANGLE statement RANGLE
    | SYMBOL HASHHASH
    | SYMBOL HASH
    | (SIXBIT | ASCII | ASCIZ) (TEXT_SLASH | TEXT_QUOTE | TEXT_APOS)
    ;

// section 1.8.5, "Left Arrow Shifting": two bracketed terms joined by the
// up-arrow (spelled '^' here - see the lexer).
leftShift: LANGLE expr RANGLE CARET LANGLE expr RANGLE;

// section 1.10, a literal: a bracketed, direct representation of one or
// more statements' worth of data, usable anywhere a symbolic data
// reference could appear.
literal: LBRACK blockStatementList? RBRACK;
