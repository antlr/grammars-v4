parser grammar ECLParser;

options {
    tokenVocab = ECLLexer;
}

program: statement* EOF;

statement
    : importStatement
    | definition
    ;

// --- IMPORT (section "IMPORT") ---------------------------------------------

importStatement
    : IMPORT importSelectorList SEMI                          # importPlain
    | IMPORT importSelector AS IDENT SEMI                      # importAliased
    | IMPORT importNameList FROM importSelector SEMI           # importFrom
    ;

importSelectorList: importSelector (COMMA importSelector)*;

importSelector: importSelectorPart (DOT importSelectorPart)*;

importSelectorPart: DOLLAR | CARET | IDENT;

importNameList: STAR | IDENT (COMMA IDENT)*;

// --- Definitions and Actions (section "Definitions", "Actions and
// Definitions") -------------------------------------------------------------
// All ECL definitions take the form
// [Scope] [ValueType] Name [(parms)] := Expression [:WorkflowServices] ;
// Any expression without a definition name is, instead, an Action.

definition
    : defModifier* typeSpec? reference paramList? ASSIGN expression workflowClause? SEMI  # valueDefinition
    | expression SEMI                                                                      # actionStatement
    ;

defModifier: EXPORT | SHARED | LOCAL;

paramList: LPAREN paramDeclList? RPAREN;

paramDeclList: paramDecl (COMMA paramDecl)*;

paramDecl: typeSpec? IDENT (EQ expression)?;

workflowClause: COLON workflowService (COMMA workflowService)*;

workflowService: IDENT (LPAREN argList? RPAREN)?;

// --- Value types (section "Value Types") ------------------------------------
// Numeric widths/scale (STRING20, DECIMAL9_2, UNSIGNED8, ...) are lexed as a
// single IDENT, so most built-in and user-defined type names are modeled
// generically as baseTypeName - see README for what this leaves out.

typeSpec
    : (UNSIGNED | CONST)+ (baseTypeName (LPAREN argList? RPAREN)?)?
    | baseTypeName (LPAREN argList? RPAREN)?
    | SET OF typeSpec
    | recordStructure
    ;

baseTypeName: IDENT;

// --- References (dotted name chains; used as assignment targets and for
// module/field qualification, section "Field and Definition Qualification")

// The scope resolution operator ("^", used once per level to skip) is always
// followed by "." before the name it resolves to, e.g. "^.x", "^^.x".
reference
    : CARET+ DOT referencePart (DOT referencePart)*
    | referencePart (DOT referencePart)*
    ;

referencePart: SELF | IDENT;

// --- Expressions and Operators (section "Expressions and Operators") -------

expression: orExpr;

orExpr: andExpr (OR andExpr)*;

andExpr: notExpr (AND notExpr)*;

notExpr: (NOT | TILDE)* comparisonExpr;

comparisonExpr: inBetweenExpr ((EQ | NE | LT | GT | LE | GE | SPACESHIP) inBetweenExpr)?;

inBetweenExpr
    : bitOrExpr (NOT? IN bitOrExpr)?
    | bitOrExpr NOT? BETWEEN bitOrExpr AND bitOrExpr
    ;

bitOrExpr: bitXorExpr (PIPE bitXorExpr)*;

bitXorExpr: bitAndExpr (CARET bitAndExpr)*;

bitAndExpr: shiftExpr (AMP shiftExpr)*;

shiftExpr: addExpr ((SHL | SHR) addExpr)*;

addExpr: mulExpr ((PLUS | MINUS) mulExpr)*;

mulExpr: unaryExpr ((STAR | SLASH | PERCENT | DIV) unaryExpr)*;

// A parenthesized type name immediately followed by an operand is a type
// cast, e.g. "(STRING)bValue" or "(INTEGER)(((c2-c1)/c2)*100.0)".
unaryExpr
    : (PLUS | MINUS)? postfixExpr
    | LPAREN typeSpec RPAREN unaryExpr
    ;

postfixExpr: primaryAtom (callSuffix | indexSuffix | DOT referencePart)*;

callSuffix: LPAREN argList? RPAREN;

indexSuffix: LBRACK sliceExpr RBRACK;

sliceExpr
    : expression (DOTDOT expression?)?
    | DOTDOT expression
    ;

// A positional argument may be omitted (just a comma placeholder) to use
// its default value - see "Passing NAMED Parameters".
argList: arg? (COMMA arg?)*;

arg
    : NAMED? IDENT ASSIGN expression
    | expression (ARROW expression)?
    ;

primaryAtom
    : literal
    | setLiteral
    | LPAREN expression RPAREN
    | LPAREN PLUS RPAREN LPAREN argList? RPAREN    // the "(+)" prefix append operator
    | recordStructure
    | moduleStructure
    | functionStructure
    | transformStructure
    | macroStructure
    | functionMacroStructure
    | SET                                           // the SET(file, field) built-in function
    | DOLLAR
    | CARET+ DOT referencePart
    | referencePart
    ;

literal: NUMBER | STRINGLIT | TRUEKW | FALSEKW;

setLiteral: LBRACK (expression (COMMA expression)*)? RBRACK;

// --- RECORD Structure (section "RECORD Structure") --------------------------

recordStructure
    : RECORD recordBaseRec? recordOpt* fieldDeclList? (ARROW fieldDeclList?)? END
    | LBRACE fieldDeclList? (ARROW fieldDeclList?)? RBRACE
    ;

recordBaseRec: LPAREN expression RPAREN;

recordOpt: COMMA IDENT (LPAREN argList? RPAREN)?;

// Fields are delimited by ";" or "," (either is accepted everywhere); the
// last field before END, before "=>", or at the end of an inline "{...}"
// need not have a trailing delimiter.
fieldDeclList: fieldDecl ((SEMI | COMMA) fieldDecl)* (SEMI | COMMA)?;

fieldDecl
    : typeSpec referencePart fieldModifiers? (ASSIGN expression)?
    | referencePart ASSIGN expression
    | expression
    ;

fieldModifiers: LBRACE fieldModifier (COMMA fieldModifier)* RBRACE;

fieldModifier: IDENT (LPAREN argList? RPAREN)?;

// --- MODULE Structure (section "MODULE Structure") --------------------------

moduleStructure: MODULE moduleBase? moduleOpt* statement* END;

moduleBase: LPAREN argList? RPAREN;

moduleOpt: COMMA IDENT (LPAREN argList? RPAREN)?;

// --- FUNCTION Structure (section "FUNCTION Structure") ----------------------

functionStructure: FUNCTION statement* RETURN expression SEMI END;

// --- TRANSFORM Structure (section "TRANSFORM Structure") --------------------
// "SELF.outfield := transformation;" and "SELF := expr;" are both ordinary
// `definition`s whose `reference` happens to start with SELF.

transformStructure: TRANSFORM transformOpt* statement* END;

transformOpt: COMMA IDENT (LPAREN argList? RPAREN)?;

// --- MACRO Structure (section "MACRO Structure") -----------------------------
// MACRO's tokenstream may end in a value expression with no trailing ";"
// (a "Value macro") rather than a statement, e.g. CrossTab's body.

macroStructure: MACRO statement* expression? ENDMACRO;

// --- FUNCTIONMACRO Structure (section "FUNCTIONMACRO Structure") -----------

functionMacroStructure: FUNCTIONMACRO statement* RETURN expression SEMI ENDMACRO;
