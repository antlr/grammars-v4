/*
 * CLAIRE grammar for ANTLR4.
 *
 * CLAIRE is Yves Caseau's functional / object-oriented / rule-based language
 * for constraint programming, planning and combinatorial optimization.
 *
 * This grammar targets the CLAIRE 3/4 "core" syntax as summarized in
 * Appendix A ("CLAIRE Description") of Caseau & Laburthe's technical report
 * "The CLAIRE Programming Language" (LIENS report 98-12, A4), and in the
 * CLAIRE 4 online reference ("CLAIRE Grammar" / "Objects and Classes" pages
 * at https://sites.google.com/view/claire4/reference). It covers:
 *   - class definitions with slot/property lists (Thing <: class(...))
 *   - method and function definitions (f(x:integer):integer -> ...)
 *   - named-value definitions (x :: value)
 *   - if/then/else as an expression/statement
 *   - for / while / until loops, let bindings
 *   - list and set literals, comprehensions and quantifiers
 *   - arithmetic, relational, and boolean/set operators
 *   - // line comments, ; line comments (legacy), and /* block *\/ comments
 *
 * It is a pragmatic subset grammar (as is common in grammars-v4 for languages
 * without a machine-readable official grammar) rather than a byte-for-byte
 * transcription of the formal appendix grammar, which is itself ambiguous
 * without the CLAIRE reader's precedence/operator tables baked in.
 */
grammar Claire;

// ---------------------------------------------------------------------
// Parser rules
// ---------------------------------------------------------------------

program
    : block+ EOF
    ;

block
    : classDef
    | functionDef
    | namedValueDef
    | statement
    ;

// --- Definitions --------------------------------------------------------

classDef
    : ID typeParams? '<:' typeRef classBody?
    ;

typeParams
    : '[' ID (',' ID)* ']'
    ;

classBody
    : '(' slotDecl (',' slotDecl)* ')'
    ;

slotDecl
    : ID ':' typeRef ('=' expr)?
    ;

namedValueDef
    : ID '::' compExpr
    ;

functionDef
    : ID '(' paramList? ')' ':' typeRef arrow body
    ;

arrow
    : '->'
    | '=>'
    ;

paramList
    : param (',' param)*
    ;

param
    : ID ':' typeRef
    ;

body
    : compExpr
    | 'let' varBinding (',' varBinding)* 'in' '(' compExpr ')'
    ;

varBinding
    : varDef ':=' compExpr
    ;

varDef
    : ID (':' typeRef)?
    ;

// --- Statements -----------------------------------------------------------

statement
    : forStmt
    | whileStmt
    | untilStmt
    | letStmt
    | whenStmt
    | caseStmt
    | tryStmt
    | branchStmt
    | conditional
    | updateStmt
    | blockStmt
    | compExpr
    ;

blockStmt
    : '(' statement+ ')'
    ;

forStmt
    : 'for' varDef 'in' compExpr statement
    ;

whileStmt
    : 'while' compExpr statement
    ;

untilStmt
    : 'until' compExpr statement
    ;

letStmt
    : 'let' varBinding (',' varBinding)* 'in' statement
    ;

whenStmt
    : 'when' varDef ':=' compExpr 'in' statement
    ;

caseStmt
    : 'case' compExpr '(' caseAlt+ ')'
    ;

caseAlt
    : typeRef statement
    ;

tryStmt
    : 'try' statement 'catch' typeRef statement
    ;

branchStmt
    : 'branch' '(' statement (',' statement)* ')'
    ;

conditional
    : 'if' compExpr statement ('else' (conditional | statement))?
    ;

updateStmt
    : updateTarget updateOp compExpr
    ;

updateTarget
    : slot
    | arrayRef
    | ID
    ;

updateOp
    : ':='
    | ':' op
    ;

// --- Expressions with operator precedence --------------------------------

compExpr
    : expr 'as' typeRef                # asExpr
    | compExpr op compExpr             # binOpExpr
    | expr                             # exprAlt
    ;

expr
    : conditional                                       # condExpr
    | 'break' '(' compExpr ')'                           # breakExpr
    | 'lambda' '[' lambdaParamList ']' '[' compExpr ']'  # lambdaExpr
    | setExpr                                            # setExprAlt
    | classInstanceExpr                                  # classInstanceExprAlt
    | call                                               # callExpr
    | slot                                               # slotExpr
    | arrayRef                                           # arrayRefExpr
    | atom                                               # atomExpr
    | '(' compExpr ')'                                   # parenExpr
    ;

lambdaParamList
    : lambdaParam (',' lambdaParam)*
    ;

lambdaParam
    : ID ':' typeRef
    ;

classInstanceExpr
    : typeRef '(' slotInit (',' slotInit)* ')'
    ;

slotInit
    : ID '=' expr
    ;

arrayRef
    : ID '[' compExpr (',' compExpr)* ']'
    ;

call
    : ID ('@' typeRef)? '(' exprList? ')'
    ;

exprList
    : compExpr (',' compExpr)*
    ;

slot
    : primary ('.' ID)+
    ;

primary
    : call
    | arrayRef
    | atom
    | '(' compExpr ')'
    ;

setExpr
    : 'set' typeTag? '(' exprList? ')'                       # setLiteral
    | 'list' typeTag? '(' exprList? ')'                      # listLiteral
    | '{' constList? '}'                                     # braceSet
    | 'list' typeTag? '{' ID 'in' expr '|' statement '}'     # listCompStmt
    | 'set' typeTag? '{' ID 'in' expr '|' statement '}'      # setCompStmt
    | 'list' typeTag? '{' compExpr '|' ID 'in' expr '}'      # listCompExpr
    | 'set' typeTag? '{' compExpr '|' ID 'in' expr '}'       # setCompExpr
    | 'forall' '(' ID 'in' expr '|' statement ')'            # forallExpr
    | 'some' '(' ID 'in' expr '|' statement ')'              # someExpr
    | 'exists' '(' ID 'in' expr '|' statement ')'            # existsExpr
    ;

typeTag
    : '<' typeRef '>'
    ;

constList
    : constant (',' constant)*
    ;

atom
    : ID
    | constant
    ;

constant
    : INT
    | FLOAT
    | STRING
    | CHAR
    | 'true'
    | 'false'
    | 'unknown'
    ;

op
    : '+' | '-' | '*' | '/' | '%' | 'mod'
    | '=' | '!=' | '<' | '>' | '<=' | '>='
    | '&' | '|'
    | '..' | 'U' | '\\'
    | '<<' | '>>'
    | '^'
    | 'and' | 'or' | 'add' | 'delete' | 'meet' | 'join' | 'cons' | 'but'
    | 'min' | 'max'
    ;

typeRef
    : 'set' '[' typeRef ']'
    | 'list' '[' typeRef ']'
    | ID ('[' typeRef (',' typeRef)* ']')?
    ;

// ---------------------------------------------------------------------
// Lexer rules
// ---------------------------------------------------------------------

INT
    : DIGIT+
    ;

FLOAT
    : DIGIT+ '.' DIGIT+ (EXPONENT)?
    | DIGIT+ EXPONENT
    ;

fragment EXPONENT
    : [eE] [+-]? DIGIT+
    ;

fragment DIGIT
    : [0-9]
    ;

STRING
    : '"' ( '\\' . | ~["\\] )* '"'
    ;

CHAR
    : '\'' . '\''
    ;

ID
    : LETTER NAMECHAR*
    ;

fragment LETTER
    : [a-zA-Z]
    ;

fragment NAMECHAR
    : [a-zA-Z0-9_?!]
    ;

LINE_COMMENT_SLASH
    : '//' ~[\r\n]* -> channel(HIDDEN)
    ;

LINE_COMMENT_SEMI
    : ';' ~[\r\n]* -> channel(HIDDEN)
    ;

BLOCK_COMMENT
    : '/*' .*? '*/' -> channel(HIDDEN)
    ;

WS
    : [ \t\r\n\u000C]+ -> channel(HIDDEN)
    ;
