parser grammar IMP77Parser;

options {
    tokenVocab = IMP77Lexer;
}

// A program is a sequence of statements - either a complete "begin ...
// end of program" (or bare "... end of program") block, or a file of
// external-only procedure definitions terminated by "end of file"
// (section "External Linkage"). This grammar accepts either closer, or
// none at all, generically.
program: statementSeq (END OF (PROGRAM | FILE))? terminator* EOF;

statementSeq: terminator* (statement (terminator+ statement)*)? terminator*;

terminator: NEWLINE | SEMI;

// Section "Labels_and_Jumps": "Any statement, excluding declarations, may
// be given one or more simple labels." This grammar does not enforce
// that restriction - see README.
statement: label* statementBody?;

label
    : SYMBOL COLON
    | SYMBOL LPAREN switchIndex RPAREN COLON
    ;

switchIndex: expression | STAR;

statementBody
    : declaration
    | procedureDefinition
    | procedureSpecification
    | externalDataSpec
    | recordFormatDeclaration
    | switchDeclaration
    | blockStatement
    | conditionalStatement
    | repetitionStatement
    | onEventStatement
    | includeStatement
    | LIST
    | ENDOFLIST
    | instructionSeq
    ;

// --- Begin blocks (section "Block Structure") -----------------------------

blockStatement: BEGIN statementSeq (END OF (PROGRAM | FILE) | END);

// --- Conditional statements (sections "Conditions", "Conditional
// Statements", "Alternative Forms") ----------------------------------------
// This follows the manual's own enumeration of forms directly, including
// the "else" abbreviation of "finish else start" (alternative form 3) and
// "unless" as a negating alternative to "if" (alternative form 2); "else
// if ..." chaining (alternative form 4) falls out of allowing a nested
// conditionalStatement as the else-part.

conditionalStatement
    : ifWord condition START statementSeq
      ( FINISH (ELSE elseTail)?
      | ELSE statementSeq FINISH
      )
    | ifWord condition THEN instructionSeq (ELSE elseTail)?
    ;

ifWord: IF | UNLESS;

elseTail
    : START statementSeq FINISH
    | instructionSeq
    | conditionalStatement
    ;

condition
    : simpleCondition ((AND simpleCondition)* | (OR simpleCondition)*)
    ;

simpleCondition
    : expression comparator expression (comparator expression)?
    | reference EQEQ reference
    | resolution
    | LPAREN condition RPAREN
    | NOT simpleCondition
    | predicateCall
    ;

comparator: EQ | NE | LT | LE | GT | GE;

// section "Procedure Parameters" aside, a {predicate call} is written
// exactly like a routine call or function call - this grammar does not
// try to distinguish it syntactically; see `reference`.
predicateCall: reference;

// --- Repetition (section "Repetition (Loops or Cycles)") -------------------

repetitionStatement
    : loopPrefix? CYCLE statementSeq REPEAT (UNTIL condition)?
    ;

loopPrefix: WHILE condition | forControl;

forControl: FOR SYMBOL EQ expression COMMA expression COMMA expression;

// "Simple forms of loop" (a single-instruction body) and the `if`/`unless`
// suffix of "Alternative Forms" item 1 are both modeled as a trailing
// qualifier on an instruction - see `qualifiedInstruction`.

// --- Instructions (assignment, calls, control transfer) -------------------

instructionSeq: andInstruction;

andInstruction: qualifiedInstruction (AND qualifiedInstruction)*;

qualifiedInstruction: simpleInstruction trailingQualifier*;

trailingQualifier
    : ifWord condition
    | WHILE condition
    | UNTIL condition
    | forControl
    ;

simpleInstruction
    : reference EQEQ reference                  # pointerAssignment
    | reference EQ expression                    # simpleAssignment
    | reference LARROW expression                # truncatingAssignment
    | resolution                                 # resolutionInstruction
    | RESULT EQ expression                       # resultAssignment
    | RESULT EQEQ reference                      # resultMapAssignment
    | RETURN                                     # returnInstruction
    | TRUEKW                                     # trueInstruction
    | FALSEKW                                    # falseInstruction
    | EXIT                                       # exitInstruction
    | CONTINUE                                   # continueInstruction
    | STOP                                       # stopInstruction
    | MONITOR                                    # monitorInstruction
    | ARROW jumpTarget                           # jumpInstruction
    | SIGNAL EVENT expression (COMMA expression)? # signalEventInstruction
    | reference                                  # callInstruction
    ;


jumpTarget: SYMBOL (LPAREN expression RPAREN)?;

// section "String Resolution"
resolution
    : reference ARROW (resolutionTarget DOT)? LPAREN expression RPAREN (DOT resolutionTarget)?
    ;

resolutionTarget: reference;

onEventStatement: ON EVENT expression (COMMA expression)* START statementSeq FINISH;

includeStatement: INCLUDE STRINGCONST;

// --- Declarations (section "Declarations" and others) ---------------------

declPrefix: OWN | CONSTANT | CONST | EXTERNAL | DYNAMIC | SYSTEM;

declaration
    : declPrefix? type declarator initIdList
    | declPrefix? type (ARRAY | NAME ARRAY) arrayDef (COMMA NEWLINE* arrayDef)*
    // Section "Procedure Parameters": a procedure heading may itself be
    // used as a formal parameter declaration, e.g.
    // "routine R(integer X)".
    | procedureHeading
    // Section "General Type Parameter": an untyped "name" parameter, e.g.
    // "name REF".
    | NAME idlist
    ;

// Section "Variables": plain, pointer ("name"), and array-pointer ("array
// name" / "name array name", or "array ({dim}) name" for a pointer to a
// multi-dimensional array) forms.
declarator
    :
    | NAME
    | ARRAY NAME
    | NAME ARRAY NAME
    | ARRAY LPAREN expression RPAREN NAME
    ;

idlist: SYMBOL (COMMA NEWLINE* SYMBOL)*;

// Section "Own Variables"/"Initialisation": each identifier in a
// declaration may carry its own initial value, assigned with "=" for an
// ordinary variable or "==" for a pointer ("name") variable.
initIdList: initId (COMMA NEWLINE* initId)*;

initId: SYMBOL ((EQ | EQEQ) expression)?;

typePrecision: SHORT | LONG | BYTE;

type
    : typePrecision? INTEGER
    | typePrecision? REAL
    | STRING LPAREN expression RPAREN
    | RECORD LPAREN recordFormatSpec RPAREN
    ;

recordFormatSpec: declList | SYMBOL | LIKE SYMBOL;

recordFormatDeclaration: RECORD FORMAT SYMBOL LPAREN declList RPAREN;

declList: declaration (COMMA NEWLINE* declaration)*;

// Section "Arrays": {adefn} ::= {idlist} "(" {pair} ("," {pair})* ")",
// optionally followed by a fill-value list (section "Initialisation").
arrayDef: adefn initList?;

adefn: idlist LPAREN pair (COMMA NEWLINE* pair)* RPAREN;

pair: expression COLON expression;

initList: EQ NEWLINE* initItem (COMMA NEWLINE* initItem)*;

initItem: expression (LPAREN (expression | STAR) RPAREN)?;

// Section "Labels and Jumps" / "Switch Vectors"
switchDeclaration: SWITCH switchDef (COMMA NEWLINE* switchDef)*;

switchDef: SYMBOL (LPAREN pair RPAREN)?;

// --- Procedures (sections "Procedures", "Parameters", "Procedure
// Specification") ----------------------------------------------------------

procedureKind
    : ROUTINE
    | type (FUNCTION | FN)
    | type MAP
    | PREDICATE
    ;

procedureHeading: EXTERNAL? procedureKind SYMBOL paramDef?;

paramDef: LPAREN declList RPAREN;

procedureDefinition: procedureHeading statementSeq END;

procedureSpecification: EXTERNAL? procedureKind SPEC SYMBOL paramDef?;

// Section "External Linkage": a data-object external specification, e.g.
// "external integer spec WAIT, CHOICE" or
// "external real array spec MEAN(-6:6)". No initialization is allowed here.
externalDataSpec: EXTERNAL type (ARRAY | NAME ARRAY)? SPEC externalSpecIdList;

externalSpecIdList: externalSpecId (COMMA NEWLINE* externalSpecId)*;

externalSpecId: SYMBOL (LPAREN pair RPAREN)?;

// --- Expressions -----------------------------------------------------------
// Precedence (loosest to tightest), from "Precedence_of_Operators":
// Highest: 1. unary '\' (not/complement)
//          2. '\', '\\', '<<', '>>'
//          3. '*', '/', '//', '&'
// Lowest:  4. '+', '-' (unary and binary), '!', '!!'
// String concatenation ('.') and the modulus bars are not in that table
// (they only apply to string/numeric operands respectively) and are
// modeled outside it, concatenation being the loosest of all.

expression: concatExpr;

concatExpr: additiveExpr (DOT additiveExpr)*;

additiveExpr: mulExpr ((PLUS | MINUS | BANGBANG | BANG) mulExpr)*;

mulExpr: powExpr ((STAR | SLASHSLASH | SLASH | AMP) powExpr)*;

// Note "2\\2\\3 = 4\\3 = 64" confirms left-to-right evaluation at this
// level, not right-associativity.
powExpr: unaryExpr ((BSLASHBSLASH | BSLASH | SHL | SHR) unaryExpr)*;

// Note 2: unary plus is not accepted.
unaryExpr: (BSLASH | MINUS)? primary;

primary
    : NUMBER
    | STRINGCONST
    | CHARCONST
    | PIPE expression PIPE
    | LPAREN expression RPAREN
    | reference
    ;

// A reference covers simple variables, array/procedure-call subscripting,
// and chained record-element selection (section "Record Element
// Selection"), e.g. R_LINK_LINK_X.
reference: SYMBOL (LPAREN argList RPAREN)? (UNDERSCORE SYMBOL (LPAREN argList RPAREN)?)*;

argList: expression (COMMA expression)*;
