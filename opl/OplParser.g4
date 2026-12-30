// OPL (Organiser Programming Language) parser.
//
// See OplLexer.g4 and README.md for the dialect targeted and sources used.
// NL and COLON are interchangeable statement separators: OPL lets several
// statements share one physical line when separated by a colon (e.g.
// "PAUSE 80 :CLS"), so both tokens are accepted anywhere a statement boundary
// is expected.

parser grammar OplParser;

options {
    tokenVocab = OplLexer;
}

// Named oplModule, not module: a parser rule named `module` is a reserved
// JS/TS identifier, and ANTLR's Antlr4ng (TypeScript) target silently
// renames the generated method to `module_()` to avoid the collision --
// which then no longer matches the entry-point name used elsewhere (e.g.
// the generic Test.ts driver, which calls the rule by its original name).
oplModule: sep? procedure (sep procedure)* sep? EOF;

procedure: PROC NAME COLON paramList? stmtList ENDP;

paramList: LPAREN (NAME (COMMA NAME)*)? RPAREN;

sep: (COLON | NL)+;

stmtList: sep? (statement (sep statement)*)? sep?;

statement:
    declarationStmt
    | assignStmt
    | ifStmt
    | whileStmt
    | doStmt
    | forStmt
    | vectorStmt
    | printStmt
    | inputStmt
    | gotoStmt
    | labelStmt
    | returnStmt
    | breakStmt
    | continueStmt
    | stopStmt
    | atStmt
    | pauseStmt
    | clsStmt
    | callStmt
    | getStmt
;

// GET/GET$/KEY/KEY$ are functions, but are also commonly used as bare
// statements that simply discard the value returned (e.g. a trailing "GET"
// used to pause until a key is pressed).
getStmt: GET | GETSTR | KEY | KEYSTR;

declarationStmt: (LOCAL | GLOBAL) varDecl (COMMA varDecl)*;
varDecl: NAME (LPAREN INT (COMMA INT)? RPAREN)?;

assignStmt: lvalue EQ expr;
lvalue: NAME (LPAREN expr (COMMA expr)? RPAREN)?;

ifStmt: IF expr stmtList (ELSEIF expr stmtList)* (ELSE stmtList)? ENDIF;

whileStmt: WHILE expr stmtList ENDWH;

doStmt: DO stmtList UNTIL expr;

// Extension beyond the verified OPL references — see README.md Notes.
forStmt: FOR NAME EQ expr TO expr (STEP expr)? stmtList NEXT NAME?;

vectorStmt: VECTOR NAME sep vectorLabelList sep? ENDV;
vectorLabelList: vectorLabel ((COMMA | sep) vectorLabel)*;
vectorLabel: NAME DCOLON?;

printStmt: PRINT (printItem? (printSep printItem?)*)?;
printItem: expr;
printSep: COMMA | SEMI;

inputStmt: INPUT lvalue (COMMA lvalue)*;

gotoStmt: GOTO NAME DCOLON?;
labelStmt: NAME DCOLON;

returnStmt: RETURN expr?;
breakStmt: BREAK;
continueStmt: CONTINUE;
stopStmt: STOP;

atStmt: AT expr COMMA expr;
pauseStmt: PAUSE expr;
clsStmt: CLS;

// A bare procedure call, e.g. "two:" or "tax:(x)".
callStmt: NAME COLON (LPAREN argList? RPAREN)?;

argList: expr (COMMA expr)*;

expr: orExpr;
orExpr: andExpr (OR andExpr)*;
andExpr: notExpr (AND notExpr)*;
notExpr: NOT notExpr | relExpr;
relExpr: addExpr ((LT | LE | GT | GE | EQ | NE) addExpr)?;
addExpr: mulExpr ((PLUS | MINUS) mulExpr)*;
mulExpr: powExpr ((STAR | SLASH | PERCENT) powExpr)*;
powExpr: unaryExpr (POW unaryExpr)*;
unaryExpr: (PLUS | MINUS) unaryExpr | primary;

primary:
    INT                                     # IntLit
    | FLOAT                                 # FloatLit
    | HEXLIT                                # HexLit
    | STRING                                # StringLit
    | GET                                   # GetExpr
    | GETSTR                                # GetStrExpr
    | KEY                                   # KeyExpr
    | KEYSTR                                # KeyStrExpr
    | PERCENT (NAME | INT)                  # CharCode
    | NAME COLON LPAREN argList? RPAREN     # ProcCall
    | NAME LPAREN argList? RPAREN           # FuncCall
    | NAME                                  # VarRef
    | LPAREN expr RPAREN                    # ParenExpr
;
