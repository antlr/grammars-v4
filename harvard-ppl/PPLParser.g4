parser grammar PPLParser;

options {
    tokenVocab = PPLLexer;
}

// A program is a sequence of user-defined function definitions
// (section 3.1) and direct statements (Appendix G's <statement>),
// separated by NEWLINE (the Return key). A blank line is a NULL
// statement (section 2.9's description of the empty <statement>
// alternative).
program: NEWLINE* (unit (NEWLINE+ unit)*)? NEWLINE* EOF;

unit: functionDefinition | statement;

// --- Function definitions (section 3.1) -----------------------------------
// As displayed (e.g. by the "?" command), a function definition is its
// header, one numbered line per stored statement, and a final numbered
// line whose body is a lone '$' closing the definition - this grammar
// follows that displayed form directly, since that is the only concrete
// textual shape for a function definition given anywhere in the manual.

functionDefinition
    : DOLLAR SYMBOL (LPAREN parameterList? RPAREN)? COLON? NEWLINE
      (numberedStatement NEWLINE)* closingStatement
    ;

parameterList: SYMBOL (COMMA SYMBOL)* (SEMI SYMBOL ((COMMA | SEMI) SYMBOL)*)?;

numberedStatement: LBRACK NUMBER RBRACK label? statement;
closingStatement: LBRACK NUMBER RBRACK DOLLAR;

// Section 3.5: a label is an identifier immediately followed by a colon
// at the beginning of a stored statement.
label: SYMBOL COLON;

// --- Statements, forms, and expressions (Appendix G's BNF) ---------------
// This follows Appendix G's grammar directly, including its form/form-1
// split (the redundancy the manual says exists only to avoid the
// "dangling ELSE" problem) and the alternate spellings the appendix gives
// for DO ("do" or a lone ';'), ELSE ("else" or "::"), and the IF prefix
// ("if expr then" or "expr =>").

statement
    : form
    | forPrefix dothruKw expression
    |
    ;

dothruKw: DOTHRU;

form
    : sform (SEMI form)?
    | ifPrefix form
    | ifPrefix form1 elseKw form
    | forPrefix doKw form
    | WHILE expression doKw form
    ;

form1
    : sform (SEMI form1)?
    | ifPrefix form1 elseKw form1
    | forPrefix doKw form1
    | WHILE expression doKw form1
    ;

sform
    : expression
    | GOTO expression
    | RETURN
    | RETURN expression
    | REPEAT form UNTIL expression
    ;

ifPrefix: IF expression THEN | expression ARROW;
forPrefix: FOR forList | forList;
// 'v <- i : f' (step defaults to one) or 'v <- i : s : f'.
forList: expression COLON expression (COLON expression)?;
doKw: DO | SEMI;
elseKw: ELSE | COLONCOLON;

// --- Expressions -----------------------------------------------------------
// Precedence (loosest to tightest), from section 6.2's table: assignment
// (right-associative) is loosest, then logical '&'/'!', then comparisons,
// then binary '+'/'-', then '*'//'/', then '^' (power, right-associative),
// then unary '+'/'-' tightest of all.

expression: assignExpr;

assignExpr: logicalExpr (ASSIGN assignExpr)?;

logicalExpr: comparisonExpr ((AMP | BANG) comparisonExpr)*;

comparisonExpr: addExpr ((EQ | LE | LT | GE | GT | NE) addExpr)*;

addExpr: mulExpr ((PLUS | MINUS) mulExpr)*;

mulExpr: powExpr ((STAR | SLASH) powExpr)*;

powExpr: unaryExpr (CARET powExpr)?;

unaryExpr: (PLUS | MINUS) unaryExpr | postfixExpr;

postfixExpr: atom postfixSuffix*;

postfixSuffix
    : LPAREN argumentList? RPAREN
    | LBRACK argumentList RBRACK
    ;

argumentList: form (COMMA form)*;

atom
    : NUMBER
    | PERCENT NUMBER
    | STRING
    | CHAR
    | SYMBOL
    | LPAREN form RPAREN
    | LBRACK argumentList? RBRACK
    ;
