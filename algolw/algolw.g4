// $antlr-format alignTrailingComments true, columnLimit 150, minEmptyLines 1, maxEmptyLinesToKeep 1, reflowComments false, useTab false
// $antlr-format allowShortRulesOnASingleLine false, allowShortBlocksOnASingleLine true, alignSemicolons hanging, alignColons hanging

grammar algolw;

options {
    caseInsensitive = true;
}

// Derived from the authoritative source, the 1972 "ALGOL W Language
// Description" (Bauer, Becker, Graham, Satterthwaite, Sites), Stanford
// University / IBM, June 1972. A copy is saved locally at
// docs/algolw-language-description-1972.pdf and is also available at
// http://www.algol60.org/docsW/algolw.pdf
//
// Like the official report, the grammar does not distinguish lexer rules
// from parser rules in its own section numbering; the split below follows
// the structure of the manual's syntax appendix:
//   Section 3   Identifiers
//   Section 4   Values and Types (constants)
//   Section 5   Declarations
//   Section 6   Expressions
//   Section 7   Statements
//
// The reference manual parameterizes most of Sections 6 and 7 by a
// metasyntactic symbol "T" that ranges over the simple types (integer,
// real, long real, complex, long complex, logical, bits, string,
// reference), producing a family of syntactically identical but type-
// specific nonterminals (e.g. <integer expression>, <real expression>).
// ANTLR has no static type system, so -- consistent with how this repo's
// algol60 grammar collapses ALGOL 60's similarly parameterized rules --
// this grammar merges every "<T foo>" family into a single untyped "foo"
// rule; type checking is semantic, not syntactic, and is out of scope for
// a parser grammar.
//
// Likewise, ALGOL W's own syntax makes <variable> (simple variable, array
// designator, field designator), <function designator>, <record
// designator> and part of <substring designator> all reduce, for an
// identifier followed by zero or more parenthesized argument lists, to
// the same surface syntax "identifier ( args ) ( args ) ...": the manual
// itself resolves the choice between them semantically (by the kind of
// quantity the identifier denotes), not syntactically. This grammar
// follows suit with a single `designator` rule.

// ---------------------------------------------------------------------
// 7. Statements / top-level program
// ---------------------------------------------------------------------

// Entry rule. Per the report's 7.: <program> ::= <statement> '.'
//            | <proper procedure declaration> '.'
//            | <T function procedure declaration> '.'
program
    : (statement | properProcedureDeclaration | functionProcedureDeclaration) Dot_ EOF
    ;

statement
    : simpleStatement
    | iterativeStatement
    | ifStatement
    | caseStatement
    ;

simpleStatement
    : block
    | assignmentStatement
    | procedureStatement
    | gotoStatement
    | standardProcedureStatement
    | assertStatement
    |
    ;

// 7.1 Blocks
block
    : blockBody statement blockEnd
    ;

blockBody
    : blockHead blockBodyItem*
    ;

blockHead
    : Begin_ (declaration Semi_)*
    ;

blockBodyItem
    : labelDefinition
    | statement Semi_
    ;

labelDefinition
    : Identifier Colon_
    ;

// Per 1.2: an identifier immediately following 'end' is itself treated as a
// comment and has no further syntactic significance.
blockEnd
    : End_ Identifier?
    ;

// 7.2 Assignment statements
assignmentStatement
    : leftPart (assignmentStatement | expression)
    ;

leftPart
    : designator Assign_
    ;

// 7.3 Procedure statements
procedureStatement
    : designator
    ;

// 7.4 Goto statements
gotoStatement
    : Goto_ Identifier
    ;

// 7.5 If statements
ifStatement
    : ifClause statement
    | ifClause simpleStatement Else_ statement
    ;

ifClause
    : If_ disjunction Then_
    ;

// 7.6 Assert statements
assertStatement
    : Assert_ disjunction
    ;

// 7.7 Case statements
caseStatement
    : caseClause Begin_ statementList blockEnd
    ;

statementList
    : statement (Semi_ statement)*
    ;

caseClause
    : Case_ disjunction Of_
    ;

// 7.8 Iterative statements
iterativeStatement
    : forClause statement
    | whileClause statement
    ;

forClause
    : For_ Identifier Assign_ forRange Do_
    ;

forRange
    : expression Step_ expression Until_ expression
    | expression Until_ expression
    | expression (Comma_ expression)*
    ;

whileClause
    : While_ disjunction Do_
    ;

// 7.9 Standard procedures (the I/O system)
standardProcedureStatement
    : Read_ LP_ inputParameterList RP_
    | ReadOn_ LP_ inputParameterList RP_
    | ReadCard_ LP_ inputParameterList RP_
    | Write_ LP_ transputParameterList RP_
    | WriteOn_ LP_ transputParameterList RP_
    | IoControl_ LP_ transputParameterList RP_
    ;

inputParameterList
    : inputParameter (Comma_ inputParameter)*
    ;

inputParameter
    : designator
    | simpleStatement
    ;

transputParameterList
    : transputParameter (Comma_ transputParameter)*
    ;

transputParameter
    : expression
    | simpleStatement
    ;

// ---------------------------------------------------------------------
// 5. Declarations
// ---------------------------------------------------------------------

declaration
    : simpleVariableDeclaration
    | arrayDeclaration
    | procedureDeclaration
    | recordClassDeclaration
    ;

// 5.1 Simple variable declarations
simpleVariableDeclaration
    : simpleType identifierList
    ;

simpleType
    : Integer_
    | Real_
    | Long_ Real_
    | Complex_
    | Long_ Complex_
    | Logical_
    | Bits_ (LP_ NumericConstant RP_)?
    | String_ (LP_ NumericConstant RP_)?
    | Reference_ LP_ identifierList RP_
    ;

identifierList
    : Identifier (Comma_ Identifier)*
    ;

// 5.2 Array declarations
arrayDeclaration
    : simpleType Array_ identifierList LP_ boundPairList RP_
    ;

boundPairList
    : boundPair (Comma_ boundPair)*
    ;

boundPair
    : expression ColonColon_ expression
    ;

// 5.3 Procedure declarations
procedureDeclaration
    : properProcedureDeclaration
    | functionProcedureDeclaration
    ;

properProcedureDeclaration
    : Procedure_ procedureHeading Semi_ properProcedureBody
    ;

functionProcedureDeclaration
    : simpleType Procedure_ procedureHeading Semi_ functionProcedureBody
    ;

properProcedureBody
    : statement
    | externalReference
    ;

functionProcedureBody
    : expression
    | blockBody expression blockEnd
    | externalReference
    ;

procedureHeading
    : Identifier (LP_ formalParameterList RP_)?
    ;

formalParameterList
    : formalParameterSegment (Semi_ formalParameterSegment)*
    ;

formalParameterSegment
    : formalType identifierList
    | formalArrayParameter
    ;

formalType
    : simpleType (Value_ | Result_ | Value_ Result_)?
    | simpleType Procedure_
    | Procedure_
    ;

formalArrayParameter
    : simpleType Array_ identifierList LP_ dimensionSpecification RP_
    ;

dimensionSpecification
    : Mult_ (Comma_ Mult_)*
    ;

externalReference
    : Fortran_ StringConstant
    | Algol_ StringConstant
    ;

// 5.4 Record class declarations
recordClassDeclaration
    : Record_ Identifier LP_ fieldList RP_
    ;

fieldList
    : simpleVariableDeclaration (Semi_ simpleVariableDeclaration)*
    ;

// ---------------------------------------------------------------------
// 6. Expressions
// ---------------------------------------------------------------------
// The eight precedence levels of 6. (disjunction .. primary) are kept,
// collapsed from the manual's eight "<T expression N>" families into a
// single chain, as explained in the file header.

expression
    : conditionalExpression
    | disjunction
    ;

// 6.8 Conditional expressions
conditionalExpression
    : ifClause expression Else_ expression
    | caseClause LP_ expressionList RP_
    ;

expressionList
    : expression (Comma_ expression)*
    ;

// 6.4 Logical expressions: disjunction (level 1), conjunction (level 2),
// negation (level 3), relation (level 4).
disjunction
    : conjunction (Or_ conjunction)*
    ;

conjunction
    : negation (And_ negation)*
    ;

negation
    : Not_ negation
    | relation
    ;

relation
    : sum (relationalOperator sum)?
    | referenceExpr Is_ Identifier
    ;

referenceExpr
    : sum
    ;

relationalOperator
    : Eq_
    | Ne_
    | Le_
    | Lt_
    | Ge_
    | Gt_
    ;

// 6.3 Arithmetic expressions: sum (level 5), term (level 6), factor (level
// 7), primary (level 8).
sum
    : (Plus_ | Minus_)? term ((Plus_ | Minus_) term)*
    ;

term
    : factor ((Mult_ | Divide_ | Div_ | Rem_) factor)*
    ;

factor
    : primary ((Exp_ | Shl_ | Shr_) primary)*
    ;

primary
    : (Abs_ | Long_ | Short_) primary
    | atom
    ;

atom
    : constant
    | LP_ expression RP_
    | blockBody expression blockEnd
    | designator
    ;

// 6.1 Variables, 6.2 Function designators, 6.6 String (substring)
// expressions, 6.7 Reference expressions (record designators): all reduce
// syntactically to "identifier" optionally followed by one or more
// parenthesized tails. See the file header for why these are merged.
designator
    : Identifier designatorTail*
    ;

designatorTail
    : LP_ (argumentList | expression Bar_ NumericConstant) RP_
    ;

argumentList
    : argument (Comma_ argument)*
    ;

// An argument may be empty (cf. 6.7.3's `NODE ( , null)`), a bare '*'
// (cf. 7.3.1's subarray designator), an expression, or (for actual
// parameters and standard-procedure parameter lists) a statement.
argument
    : expression
    | statement
    | Mult_
    |
    ;

// ---------------------------------------------------------------------
// 4. Values and types (constants)
// ---------------------------------------------------------------------

constant
    : NumericConstant
    | BitConstant
    | StringConstant
    | True_
    | False_
    | Null_
    ;

// ---------------------------------------------------------------------
// Lexer: reserved words (2.1)
// ---------------------------------------------------------------------

Abs_
    : 'abs'
    ;

Algol_
    : 'algol'
    ;

And_
    : 'and'
    ;

Array_
    : 'array'
    ;

Assert_
    : 'assert'
    ;

Begin_
    : 'begin'
    ;

Bits_
    : 'bits'
    ;

Case_
    : 'case'
    ;

Complex_
    : 'complex'
    ;

Div_
    : 'div'
    ;

Do_
    : 'do'
    ;

Else_
    : 'else'
    ;

End_
    : 'end'
    ;

False_
    : 'false'
    ;

For_
    : 'for'
    ;

Fortran_
    : 'fortran'
    ;

// Covers both the single-word 'goto' and the two-word 'go to' forms
// documented in 7.4.
Goto_
    : 'go' Ws* 'to'
    ;

If_
    : 'if'
    ;

Integer_
    : 'integer'
    ;

IoControl_
    : 'iocontrol'
    ;

Is_
    : 'is'
    ;

Logical_
    : 'logical'
    ;

Long_
    : 'long'
    ;

Null_
    : 'null'
    ;

Of_
    : 'of'
    ;

Or_
    : 'or'
    ;

Procedure_
    : 'procedure'
    ;

Read_
    : 'read'
    ;

ReadCard_
    : 'readcard'
    ;

ReadOn_
    : 'readon'
    ;

Real_
    : 'real'
    ;

Record_
    : 'record'
    ;

Reference_
    : 'reference'
    ;

Rem_
    : 'rem'
    ;

Result_
    : 'result'
    ;

Shl_
    : 'shl'
    ;

Short_
    : 'short'
    ;

Shr_
    : 'shr'
    ;

Step_
    : 'step'
    ;

String_
    : 'string'
    ;

Then_
    : 'then'
    ;

True_
    : 'true'
    ;

Until_
    : 'until'
    ;

Value_
    : 'value'
    ;

While_
    : 'while'
    ;

WriteOn_
    : 'writeon'
    ;

Write_
    : 'write'
    ;

// ---------------------------------------------------------------------
// Lexer: basic symbols (2.1)
// ---------------------------------------------------------------------

Assign_
    : ':='
    ;

Bar_
    : '|'
    ;

Colon_
    : ':'
    ;

ColonColon_
    : '::'
    ;

Comma_
    : ','
    ;

Divide_
    : '/'
    ;

Dot_
    : '.'
    ;

// The original report's "not" symbol is the EBCDIC character '¬', which is
// absent from most keyboards and source-file encodings; '~' is accepted as
// a common ASCII substitute used by several surviving ALGOL W ports.
Eq_
    : '='
    ;

Exp_
    : '**'
    ;

Ge_
    : '>='
    ;

Gt_
    : '>'
    ;

Le_
    : '<='
    ;

Lt_
    : '<'
    ;

Minus_
    : '-'
    ;

Mult_
    : '*'
    ;

Ne_
    : '¬='
    | '~='
    ;

Not_
    : '¬'
    | '~'
    ;

LP_
    : '('
    ;

RP_
    : ')'
    ;

Plus_
    : '+'
    ;

Semi_
    : ';'
    ;

// ---------------------------------------------------------------------
// Lexer: identifiers, constants, comments, whitespace
// ---------------------------------------------------------------------

// 3. Identifiers
Identifier
    : Letter (Letter | Digit | '_')*
    ;

fragment Letter
    : [a-z]
    ;

fragment Digit
    : [0-9]
    ;

// 4.1 Numbers. Collapses <integer constant>, <unscaled real>, <real
// constant>, <scale factor>, <imaginary constant>, <long real constant>
// and <long complex constant> into one token; which of these a given
// NumericConstant denotes is a semantic question, not a syntactic one.
NumericConstant
    : UnscaledReal ScaleFactor? NumSuffix?
    | Digit+ ScaleFactor NumSuffix?
    | Digit+ NumSuffix?
    ;

fragment UnscaledReal
    : Digit+ '.' Digit+
    | '.' Digit+
    | Digit+ '.'
    ;

fragment ScaleFactor
    : '\'' ('+' | '-')? Digit+
    ;

// The 'I' (imaginary) / 'L' (long) suffixes may appear in either order.
fragment NumSuffix
    : 'i' 'l'?
    | 'l' 'i'?
    ;

// 4.3 Bit sequences
BitConstant
    : '#' HexDigit+
    ;

fragment HexDigit
    : [0-9a-f]
    ;

// 4.4 Strings. A doubled string quote denotes a single embedded quote.
StringConstant
    : '"' ('""' | ~["\r\n])* '"'
    ;

// comment <any text not containing ';'> ';' -- has no effect on meaning.
// (ANTLR lexer rules cannot negate a multi-character token directly, so
// the literal text of the keyword is matched inline, as algol60.g4 does
// for the same restriction.)
Comment
    : 'comment' ~[;]* ';' -> channel(HIDDEN)
    ;

WS
    : Ws -> channel(HIDDEN)
    ;

fragment Ws
    : [ \t\r\n]+
    ;
