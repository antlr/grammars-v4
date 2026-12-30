parser grammar LuasingParser;

options {
    tokenVocab = LuasingLexer;
}

compilationUnit: NEWLINE* topLevelItem (NEWLINE+ topLevelItem)* NEWLINE* EOF;

topLevelItem
    : namespaceDecl
    | includeDecl
    | taskDecl
    | recordDecl
    | enumDecl
    | aliasDecl
    | constDecl
    | globalDecl
    | makeDecl
    | heapDecl
    ;

// Header (.lsgh) files declare their namespace once.
namespaceDecl: NAMESPACE ID;

// Real Luasing expands 'include' before lexing; this grammar models it as an
// ordinary top-level statement instead, which is sufficient for parsing a
// single .lsg/.lsgh file in isolation. See README.
includeDecl: INCLUDE STRING_LIT (AS ID)?;

heapDecl: HEAP intLiteral;

// Bodyless variable declaration, valid only in header files.
globalDecl: GLOBAL ID COLON type_;

constDecl: CONST ID COLON type_ ASSIGN expr;

makeDecl: MAKE ID COLON type_ ASSIGN expr;

taskDecl
    // The body is optional so a header (.lsgh) file's bodyless task
    // declarations parse with the same rule as an ordinary .lsg definition;
    // the real compiler, not this grammar, enforces that a header's tasks
    // have no body and an .lsg file's tasks do.
    : EXPORT? TASK ID LPAREN paramList? RPAREN (ARROW type_)? (NEWLINE+ block END)?
    | FOREIGN STRING_LIT? TASK ID LPAREN paramList? RPAREN (ARROW type_)?
    ;

paramList: param (COMMA param)* COMMA?;

param: MUT? ID COLON type_;

recordDecl: PACKED? (RECORD | UNION) ID NEWLINE+ fieldDecl (NEWLINE+ fieldDecl)* NEWLINE+ END;

fieldDecl: ID COLON type_;

enumDecl: ENUM ID NEWLINE+ enumMember (NEWLINE+ enumMember)* NEWLINE+ END;

enumMember: ID (ASSIGN intLiteral)?;

aliasDecl: ALIAS ID ASSIGN type_;

type_
    : POINTER (LBRACK type_ RBRACK)?
    | BYTES LBRACK intLiteral RBRACK
    | INTEGER_T (LBRACK intLiteral RBRACK)?
    | REAL_T
    | BOOLEAN_T
    | TEXT_T
    | NOTHING
    | fixedWidthType
    | TASK LPAREN typeList? RPAREN (ARROW type_)?
    | qualifiedId
    ;

fixedWidthType: U8 | U16 | U32 | U64 | I8 | I16 | I32 | I64;

typeList: type_ (COMMA type_)* COMMA?;

qualifiedId: ID (DOT ID)?;

// --- Statements -----------------------------------------------------------

block: (stmt NEWLINE+)*;

stmt
    : makeDecl
    | assignStmt
    | ifChain
    | whileStmt
    | repeatStmt
    | forStmt
    | matchStmt
    | BREAK
    | CONTINUE
    | giveStmt
    | expr
    ;

assignStmt: expr assignOp expr;

assignOp
    : ASSIGN
    | PLUS_ASSIGN | MINUS_ASSIGN | STAR_ASSIGN | SLASH_ASSIGN | PERCENT_ASSIGN
    | AMP_ASSIGN | PIPE_ASSIGN | CARET_ASSIGN | LSHIFT_ASSIGN | RSHIFT_ASSIGN
    ;

ifChain
    : WHEN expr NEWLINE+ block
      (OTHERWISE WHEN expr NEWLINE+ block)*
      (OTHERWISE NEWLINE+ block)?
      END
    ;

whileStmt: WHILE expr NEWLINE+ block END;

repeatStmt: REPEAT NEWLINE+ block END;

forStmt: FOR ID IN expr RANGE expr NEWLINE+ block END;

matchStmt
    : MATCH expr NEWLINE+
      (CASE caseValueList NEWLINE+ block)+
      (OTHERWISE NEWLINE+ block)?
      END
    ;

caseValueList: caseValue (COMMA caseValue)*;

caseValue: MINUS? intLiteral | qualifiedId;

giveStmt: GIVE expr?;

// --- Expressions ------------------------------------------------------------
// Precedence (loosest to tightest), confirmed in part from the compiler's
// recursive-descent parser and in part inferred for the unconfirmed upper
// levels (or/and, the three bitwise levels, equality, comparison, shift,
// add) using the conventional C-like ordering documented in the README:
//   or  <  and  <  bitor  <  bitxor  <  bitand  <  equality  <  comparison
//   <  shift  <  add  <  mul  <  cast  <  unary  <  postfix  <  primary
// A comparison is intentionally not chainable (the real compiler rejects
// chained comparisons such as "a < b < c", directing the user to "&&").

expr: orExpr;

orExpr: andExpr ((OR | OROR) andExpr)*;

andExpr: bitOrExpr ((AND | ANDAND) bitOrExpr)*;

bitOrExpr: bitXorExpr (PIPE bitXorExpr)*;

bitXorExpr: bitAndExpr (CARET bitAndExpr)*;

bitAndExpr: equalityExpr (AMP equalityExpr)*;

equalityExpr: comparisonExpr ((EQEQ | NEQ) comparisonExpr)*;

comparisonExpr: shiftExpr ((LT | GT | LE | GE) shiftExpr)?;

shiftExpr: addExpr ((LSHIFT | RSHIFT) addExpr)*;

addExpr: mulExpr ((PLUS | MINUS) mulExpr)*;

mulExpr: castExpr ((STAR | SLASH | PERCENT) castExpr)*;

castExpr: unaryExpr (AS type_)*;

unaryExpr
    : (MINUS | NOT | BANG | STAR | AMP) unaryExpr
    | postfixExpr
    ;

postfixExpr
    : primary postfixOp*
    ;

postfixOp
    : DOT ID
    | LBRACK expr RBRACK
    | LPAREN argList? RPAREN
    ;

argList: expr (COMMA expr)* COMMA?;

primary
    : intLiteral
    | REAL_LIT
    | TRUE_
    | FALSE_
    | STRING_LIT
    | TEMPLATE_LIT
    | NULL_
    | ZERO
    | sizeofExpr
    | ID
    | LPAREN expr RPAREN
    | arrayLiteral
    ;

sizeofExpr: SIZEOF LPAREN type_ RPAREN;

arrayLiteral: LBRACK expr (COMMA expr)* COMMA? RBRACK;

intLiteral: DEC_INT | HEX_INT | BIN_INT;
