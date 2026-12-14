/*
BSD 3-Clause License

Copyright (c) 2026 T.Hino(takahino)
All rights reserved.

Redistribution and use in source and binary forms, with or without
modification, are permitted provided that the following conditions are met:

1. Redistributions of source code must retain the above copyright notice, this
   list of conditions and the following disclaimer.

2. Redistributions in binary form must reproduce the above copyright notice,
   this list of conditions and the following disclaimer in the documentation
   and/or other materials provided with the distribution.

3. Neither the name of the copyright holder nor the names of its
   contributors may be used to endorse or promote products derived from
   this software without specific prior written permission.

THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS"
AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE
FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL
DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR
SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY,
OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
*/

/*
Parser for the Curl language (the rich internet application language).

Written from the Curl Developer's Guide 8.0 (the language chapters) and real
code published under the Apache License 2.0 (Curl External Library, Curl Lib).

Keywords are decided by the lexer (see CurlLexer.g4):
  - the head right after '{': IF / FOR / DEFINE_PROC and so on; text-taking heads are TEXT_HEAD
  - reserved words (THEN / ELSE / DO ...) and word operators (AND / ASA ...): anywhere except after '.'
  - statement starters (LET / SET / DEF / FIELD): only when they start a statement
  - contextual words (IN / TO / KEY ...): always that type; the rule name accepts them as names

Entry rule: file
*/

// $antlr-format alignTrailingComments true, columnLimit 150, minEmptyLines 1, maxEmptyLinesToKeep 1, reflowComments false, useTab false
// $antlr-format allowShortRulesOnASingleLine false, allowShortBlocksOnASingleLine true, alignSemicolons hanging, alignColons hanging

parser grammar CurlParser;

options {
    tokenVocab = CurlLexer;
}

// ---------------------------------------------------------------------------
// Files and curly expressions
// ---------------------------------------------------------------------------

// The top level is a sequence of text (which is displayed) and curly expressions.
file
    : topItem* EOF
    ;

topItem
    : TEXT
    | VERBATIM
    | curly
    ;

curly
    : LBRACE form? RBRACE
    ;

// Chosen by the head token. When the head is an ordinary name (IDENT and so on), the generic form call.
form
    : defineProc
    | procExpr
    | procType
    | defineClass
    | defineMacro
    | memberDef
    | inheritsForm
    | ifForm
    | ifNonNull
    | unlessForm
    | switchForm
    | typeSwitch
    | forForm
    | whileForm
    | untilForm
    | tryForm
    | onForm
    | valueForm
    | doForm
    | letStmt
    | setStmt
    | defStmt
    | fieldForm
    | textForm
    | call
    ;

// {field public x:int = 0 {@Annotation}}. A field in braces can be followed by annotations (curly expressions read by
// library macros). Macro patterns ({field ?modifier:tokens ?name:identifier : ?type:identifier}) are read as the generic form.
fieldForm
    : fieldStmt curly*
    | FIELD callItem*
    ;

// ---------------------------------------------------------------------------
// Definitions
// ---------------------------------------------------------------------------

// {define-proc public inline {name params}:ret body}
defineProc
    : DEFINE_PROC name* namedSignature returnType? codeBlock
    ;

// {proc {params}:ret body}
procExpr
    : PROC procSignature returnType? codeBlock
    ;

// {proc-type {int, String}:bool} (a procedure type; each element of the signature is a type or name:type).
// Real code also has a body ({proc-type {t:GuiTest}:void body}), so a body is accepted too.
procType
    : PROC_TYPE procTypeSignature returnType? codeBlock
    ;

procTypeSignature
    : LBRACE (procTypeParam (COMMA procTypeParam)* COMMA?)? RBRACE
    ;

procTypeParam
    : (name COLON)? type (EQ expr)?
    | ELLIPSIS typeAnn?
    ;

// {method / getter / setter / constructor / factory modifiers {name params}:ret body}
memberDef
    : (METHOD | GETTER | SETTER | CONSTRUCTOR | FACTORY) name* namedSignature returnType? codeBlock
    ;

// {define-class public open Name {inherits A, B} members}. A class with type parameters is written {Name-of t:Type}.
defineClass
    : DEFINE_CLASS name* (namedSignature | name) classItem*
    ;

// MACRO_VAR is where a macro template inserts a list of members ({define-class ?name ... ?members})
classItem
    : fieldStmt
    | letStmt
    | defStmt
    | setStmt
    | curly
    | MACRO_VAR
    ;

// {inherits A, B}. Also used in macro patterns ({inherits ?:tokens}), so the body is read like the generic form.
inheritsForm
    : INHERITS callItem*
    ;

// {define-macro public {name pattern...} body}. The pattern is read as a generic curly expression.
defineMacro
    : DEFINE_MACRO name* curly codeBlock
    ;

namedSignature
    : LBRACE name params? RBRACE
    ;

procSignature
    : LBRACE params? RBRACE
    ;

params
    : param (COMMA param)* COMMA?
    ;

// name:type = default (a parameter with a default is passed by keyword), ...:type (the rest arguments)
param
    : name typeAnn? (EQ expr)?
    | ELLIPSIS typeAnn?
    ;

typeAnn
    : COLON type
    ;

// :type, or :(type, name:type) (multiple return values; names are optional)
returnType
    : COLON (type | LPAREN (returnItem (COMMA returnItem)* COMMA?)? RPAREN)
    ;

returnItem
    : (name COLON)? type
    ;

// #type is a type that allows null. Types such as {Array-of int} are curly expressions.
type
    : HASH? typeAtom
    ;

typeAtom
    : name (DOT name)*
    | curly
    ;

// ---------------------------------------------------------------------------
// Statements and code blocks (inside a code block, let / set / def / field can be written without braces;
// there are no separators)
// ---------------------------------------------------------------------------

codeBlock
    : statement*
    ;

statement
    : letStmt
    | setStmt
    | defStmt
    | fieldStmt
    | expr
    ;

// let modifiers name:type = value, name:type = value; let (a:int, b:int) = value
letStmt
    : LET name* letBinding (COMMA letBinding)*
    | LET name* bindList (EQ expr)?
    ;

letBinding
    : name typeAnn? (EQ expr)?
    ;

setStmt
    : SET expr EQ expr
    ;

defStmt
    : DEF name* (name typeAnn? | bindList) EQ expr
    ;

fieldStmt
    : FIELD name* name typeAnn? (EQ expr)?
    ;

bindList
    : LPAREN bindVar (COMMA bindVar)* RPAREN
    ;

bindVar
    : name typeAnn?
    ;

// ---------------------------------------------------------------------------
// Control
// ---------------------------------------------------------------------------

ifForm
    : IF expr THEN codeBlock elseifClause* elseClause?
    ;

elseifClause
    : ELSEIF expr THEN codeBlock
    ;

elseClause
    : ELSE codeBlock
    ;

// {if-non-null name = expr, expr then ...} (then, when none of them is null)
ifNonNull
    : IF_NON_NULL nonNullTest (COMMA nonNullTest)* THEN codeBlock elseifClause* elseClause?
    ;

nonNullTest
    : (name typeAnn? EQ)? expr
    ;

unlessForm
    : UNLESS expr DO codeBlock
    ;

switchForm
    : SWITCH expr COMPLETE? (USING switchOp)? switchCase* elseClause?
    ;

switchOp
    : EQEQ
    | NEQ
    | LT
    | GT
    | LE
    | GE
    | ISA
    | name
    ;

switchCase
    : CASE expr (COMMA expr)* DO codeBlock
    ;

typeSwitch
    : TYPE_SWITCH expr typeCase* elseClause?
    ;

typeCase
    : CASE (name COLON)? type DO codeBlock
    ;

// {for [tag = name,] range or elements do body}
forForm
    : FOR (loopTag COMMA)? (forRange | forIn) DO codeBlock
    ;

loopTag
    : name EQ name
    ;

// i:int = 0 to n step 2 (to / below / above / downto)
forRange
    : name typeAnn? EQ expr (TO | BELOW | ABOVE | DOWNTO) expr (STEP expr)?
    ;

// x in c, x key k in c, key k in c, (x, y) in c
forIn
    : name typeAnn? (KEY name typeAnn?)? IN expr
    | KEY name typeAnn? IN expr
    | bindList (KEY name typeAnn?)? IN expr
    // A macro template ({for ?v ?maybe-key in ?c do}; ?maybe-key is replaced by nothing or by "key name")
    | name name+ IN expr
    ;

whileForm
    : WHILE (loopTag COMMA)? expr DO codeBlock
    ;

untilForm
    : UNTIL (loopTag COMMA)? expr DO codeBlock
    ;

tryForm
    : TRY codeBlock catchClause* finallyClause?
    ;

catchClause
    : CATCH name typeAnn DO codeBlock
    ;

finallyClause
    : FINALLY codeBlock
    ;

// {on e:Action at w:CommandButton do body}
onForm
    : ON (name COLON)? type (AT name typeAnn?)? DO codeBlock
    ;

valueForm
    : VALUE codeBlock
    ;

doForm
    : DO codeBlock
    ;

// ---------------------------------------------------------------------------
// Text-taking heads ({bold color = "red", text}, {parameter x, description})
// After the leading "name = value," and code arguments, the lexer reads the rest as text.
// ---------------------------------------------------------------------------

textForm
    : TEXT_HEAD textArgs? textItem*
    ;

// The leading arguments. The lexer switches to text at the comma after the code arguments, so when text follows
// there is always a comma. The forms without a trailing comma are limited to "name = value" and simple expressions,
// to avoid reading {purpose ...} in {doc-next {purpose ...}} as a code argument (rather than a child of the text).
textArgs
    : textArg (COMMA textArg)* COMMA
    | kwArg (COMMA textArg)*
    | bareTextArg
    ;

// {parameter x}, {parameter (x, y)}, {parameter ...}
bareTextArg
    : name
    | parenExpr
    | ELLIPSIS
    ;

textArg
    : kwArg
    | expr
    ;

textItem
    : TEXT
    | VERBATIM
    | curly
    ;

// ---------------------------------------------------------------------------
// The generic form (calls, object creation, unknown macros): after the head, any sequence of expressions,
// keyword arguments, commas, keywords and symbols
// ---------------------------------------------------------------------------

call
    : postfixExpr callItem*
    ;

// returnType is the return type in macros that define methods
// ({remote-method public {f x:int}:(e:#String, #Array) ...}).
callItem
    : kwArg
    | statement
    | returnType
    | COMMA
    | word
    | punct
    ;

kwArg
    : name EQ expr
    ;

word
    : THEN
    | ELSE
    | ELSEIF
    | DO
    | CATCH
    | FINALLY
    | CASE
    ;

punct
    : EQ
    | COLON
    | HASH
    | STAR
    | SLASH
    | PLUS
    | MINUS
    | UMINUS
    | AMP
    | EQEQ
    | NEQ
    | LT
    | GT
    | LE
    | GE
    | DOT
    | AND
    | OR
    | NOT
    | DIV
    | MOD
    | REM
    | ASA
    | ISA
    | QUESTION
    | OTHER
    ;

// ---------------------------------------------------------------------------
// Expressions (from the lowest precedence; "Operator precedence" in the Developer's Guide)
// ---------------------------------------------------------------------------

expr
    : orExpr
    ;

orExpr
    : andExpr (OR andExpr)*
    ;

andExpr
    : notExpr (AND notExpr)*
    ;

notExpr
    : NOT notExpr
    | relExpr
    ;

relExpr
    : concatExpr (relOp concatExpr | ISA type)*
    ;

relOp
    : EQEQ
    | NEQ
    | LT
    | GT
    | LE
    | GE
    ;

concatExpr
    : addExpr (AMP addExpr)*
    ;

addExpr
    : mulExpr ((PLUS | MINUS) mulExpr)*
    ;

mulExpr
    : asaExpr ((STAR | SLASH | DIV | MOD | REM) asaExpr)*
    ;

asaExpr
    : unaryExpr (ASA type)*
    ;

// #type (a type that allows null) can also be written where a type is passed as a value
// ({switch x using isa case #DateTime do ...}).
unaryExpr
    : UMINUS unaryExpr
    | HASH unaryExpr
    | postfixExpr
    ;

postfixExpr
    : primary postfixOp*
    ;

postfixOp
    : DOT name
    | LBRACK expr (COMMA expr)* RBRACK
    ;

primary
    : literal
    | name
    | ELLIPSIS
    // ?{...} embeds an expression in a macro template
    | QUESTION curly
    | curly
    | parenExpr
    ;

parenExpr
    : LPAREN (expr (COMMA expr)*)? RPAREN
    ;

literal
    : NUMBER
    | QUANTITY
    | STRING
    | CHAR
    | VERBATIM
    ;

// A name. Contextual words can be names too, and so can macro pattern variables (?name).
name
    : IDENT
    | MACRO_VAR
    | IN
    | TO
    | BELOW
    | ABOVE
    | DOWNTO
    | STEP
    | KEY
    | AT
    | FROM
    | USING
    | COMPLETE
    | OF
    ;