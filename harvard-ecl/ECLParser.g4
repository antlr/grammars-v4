parser grammar ECLParser;

options {
    tokenVocab = ECLLexer;
}

// Entry point. A program is the sequence of top-level "commands" the
// interactive ECL system would read from a file, each terminated the way
// section 3 of the manual shows: a form followed by ';' (no printout) or '$'
// (print the result), or a bare terminator on its own.
program: command* EOF;

command
    : form (SEMI | DOLLAR)
    | SEMI
    | DOLLAR
    ;

// --- Statements --------------------------------------------------------
// stat: form | form => form | ID : stat   (manual's own grammar, section's
// final appendix)

stat
    : label=ID COLON stat
    | form (EXITARROW form)?
    ;

statList: stat (SEMI stat)*;

// --- Blocks and declarations ---------------------------------------------

blockForm: beginTok declStar statList endTok;

beginTok: BEGIN | BEGINB;
endTok: END | ENDB;

declStar: (declStmt SEMI)*;

declStmt: DECL idList COLON form initOpt;

idList: ID (COMMA ID)*;

initOpt: (declBindClass form)?;

declBindClass: BYVAL | SHARED | LIKE;

// --- Expressions (forms) --------------------------------------------------
// Precedence (loosest to tightest) follows the numeric priorities given in
// section 4 of the manual: assignment/NASSIGN (50) < OR (100) < AND (125) <
// relational (150) < additive/"::" (175) < multiplicative (200) <
// IE/"/*"/"*/"  (253) < unary prefixes < postfix < primary. See the README
// for the operators this grammar does not attempt to place in this chain
// (the conditional "->" form) and for why AND/OR/NOT/GT/GE/LE/LT are fixed
// keywords here instead of ordinary rebindable operator identifiers.

form: iterationForm | assignForm;

// The index variable is itself optional: "TO 5 DO x <- x + 1" is a valid
// fixed-count loop with no bound index name (manual, section 2.6).
iterationForm
    : (FOR ID)? (FROM from_=form)? (BY by_=form)? (TO to_=form)?
      ((WHILE whileForm=form) | (TILL tillForm=form))?
      DO body=form
    ;

assignForm: orForm ((ASSIGN | NASSIGN) assignForm)?;

orForm: andForm (OR andForm)*;

andForm: relForm (AND relForm)*;

relForm: addForm ((GT | GE | LE | LT | EQ) addForm)*;

addForm: mulForm ((PLUS | MINUS | COLONCOLON) mulForm)*;

mulForm: commentForm ((STAR | SLASH) commentForm)*;

commentForm: unaryForm ((IE_ | SLASHSTAR | STARSLASH) unaryForm)*;

unaryForm
    : (MINUS | NOT | IE_ | SLASHSTAR) unaryForm
    | postfixForm
    ;

postfixForm: primary postfixOp*;

postfixOp
    : LBRACK form (COMMA form)* RBRACK
    | DOT ID
    | LPAREN argList? RPAREN
    ;

argList: form (COMMA form)*;

primary
    : INT_LIT
    | REAL_LIT
    | CHAR_LIT
    | SYMBOL_LIT
    | STRING_LIT
    | TRUE_
    | FALSE_
    | NIL
    | ID
    | modeConst
    | GOTO ID
    | LPAREN form RPAREN
    | blockForm
    | procForm
    | dataGenForm
    | seqMode
    | vectorMode
    | structMode
    | genericForm
    ;

modeConst
    : BOOL | INT | REAL | CHAR | REF | MODE | SYMBOL | STRING | ROUTINE | FORM
    | ARITH | ATOM | BASIC | DDB | DTPR | PORT | THUNK | LTHUNK
    ;

// --- Procedure constants ---------------------------------------------------
// EXPR(params; resultmode) body   and   PROC(params; resultmode) body
// (manual's form9 production: "EXPR ( exprl ; form ) spec" / "PROC ( proclist
// ; form ) spec"). This grammar models PROC identically to EXPR, since the
// manual's grammar gives them the same shape and the text explaining any
// difference between them was not among the parts of the manual read for
// this grammar - see README.

procForm: (EXPR | PROC) LPAREN paramList? SEMI resultMode=form RPAREN specBody;

paramList: param (COMMA param)*;

param: ID COLON form paramBindClass?;

paramBindClass: BYVAL | SHARED | LIKE | UNEVAL | LISTED;

specBody
    : LPAREN form RPAREN
    | blockForm
    | genericForm
    ;

// --- Data generation ---------------------------------------------------
// CONST(mode OF v1, v2, ...) / ALLOC(mode SIZE d1, d2, ...) / (mode BYVAL v)
// (manual's form9 "regionspec ( form init )", regionspec: CONST | ALLOC).

dataGenForm: (CONST | ALLOC) LPAREN modeForm=form dataInit? RPAREN;

dataInit
    : OF argList
    | SIZE argList
    | BYVAL form
    ;

// --- Mode constructors -------------------------------------------------
// SEQ(mode), VECTOR(mode): a homogeneous row/vector of the given mode.
// STRUCT(field:mode, ...): a record. The exact field syntax inside STRUCT(...)
// was not among the verbatim-confirmed parts of the manual for this grammar;
// "ID COLON form" mirrors the shape used everywhere else a name is bound to a
// mode (DECL, EXPR params), and is this grammar's best-effort reconstruction
// - see README.

seqMode: SEQ LPAREN form RPAREN;
vectorMode: VECTOR LPAREN form RPAREN;
structMode: STRUCT LPAREN (structField (COMMA structField)*)? RPAREN;
structField: ID COLON form;

// --- Generic forms -------------------------------------------------------
// GENERIC(fmstr) genstat+ END, where each genstat is one of:
//   [modeguard] => result
//   [modeguard] valueguard => result
//   valueguard => result
// (manual's own grammar: "spec: GENERIC ( fmstr ) genbody sem END", "genstat:
// [fmstr] => form, [fmstr] form => form, form => form").

genericForm: GENERIC LPAREN paramList? RPAREN genStatList SEMI? END;

genStatList: genStat (SEMI genStat)*;

genStat: (LBRACK paramList? RBRACK)? guard=form? EXITARROW result=form;
