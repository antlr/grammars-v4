/*
BSD License

Copyright (c) 2026, Tom Everett
All rights reserved.

Redistribution and use in source and binary forms, with or without
modification, are permitted provided that the following conditions
are met:

1. Redistributions of source code must retain the above copyright
   notice, this list of conditions and the following disclaimer.
2. Redistributions in binary form must reproduce the above copyright
   notice, this list of conditions and the following disclaimer in the
   documentation and/or other materials provided with the distribution.
3. Neither the name of Tom Everett nor the names of its contributors
   may be used to endorse or promote products derived from this software
   without specific prior written permission.

THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
"AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR
A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT
HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT
LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
(INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
*/

// Grammar for the Mercury programming language (https://mercurylang.org/).
// Mercury's clause/term syntax derives from Prolog (see ../prolog/prolog.g4
// for the sibling grammar), but adds its own module system, strong static
// typing, mode declarations and determinism annotations. This grammar
// covers that module/type/mode/determinism layer plus a Prolog-like goal
// and term language sufficient to parse ordinary Mercury source modules.

grammar mercury;

// $antlr-format alignTrailingComments true, columnLimit 150, minEmptyLines 1, maxEmptyLinesToKeep 1, reflowComments false, useTab false

// ---------------------------------------------------------------------
// Top level
// ---------------------------------------------------------------------

program
    : item* EOF
    ;

item
    : directive
    | clause
    ;

directive
    : ':-' directiveBody END
    ;

directiveBody
    : 'module' qualifiedName                        # moduleDirective
    | 'end_module' qualifiedName                     # endModuleDirective
    | 'interface'                                    # interfaceDirective
    | 'implementation'                                # implementationDirective
    | ('import_module' | 'use_module') qualifiedNameList # importDirective
    | 'include_module' qualifiedNameList              # includeModuleDirective
    | 'type' typeDefn                                 # typeDirective
    | 'inst' instDefn                                 # instDirective
    | 'mode' modeDefn                                 # modeDirective
    | 'pred' predDecl                                 # predDirective
    | 'func' funcDecl                                 # funcDirective
    | 'pragma' term                                   # pragmaDirective
    | 'initialise' term                               # initialiseDirective
    | 'finalise' term                                 # finaliseDirective
    | goal                                            # goalDirective
    ;

// A fact is a head term with no body; a rule has a ':-' separated body.
clause
    : term ':-' goal END # ruleClause
    | term END           # factClause
    ;

// ---------------------------------------------------------------------
// Module names
// ---------------------------------------------------------------------

qualifiedName
    : NAME ('.' NAME)*
    ;

qualifiedNameList
    : qualifiedName (',' qualifiedName)*
    ;

// ---------------------------------------------------------------------
// Type declarations: `:- type color ---> red ; green ; blue.`
// ---------------------------------------------------------------------

typeDefn
    : typeHead '--->' ctorDefns # discriminatedUnionType
    | typeHead '==' type_       # typeEquivalence
    | typeHead                  # abstractType
    ;

typeHead
    : NAME ('(' typeVarList ')')?
    ;

typeVarList
    : VARIABLE (',' VARIABLE)*
    ;

ctorDefns
    : ctorDefn (';' ctorDefn)*
    ;

ctorDefn
    : NAME ('(' ctorArgList ')')?
    ;

ctorArgList
    : ctorArg (',' ctorArg)*
    ;

ctorArg
    : type_
    ;

type_
    : VARIABLE                                        # typeVar
    | NAME ('(' type_ (',' type_)* ')')?              # typeCtor
    | '(' type_ ')'                                    # typeParen
    | '[' (type_ (',' type_)* ('|' type_)?)? ']'       # typeListSugar
    ;

// ---------------------------------------------------------------------
// Inst declarations: `:- inst nonempty == bound([ground | ground]).`
// ---------------------------------------------------------------------

instDefn
    : NAME ('(' typeVarList ')')? '==' type_
    ;

// ---------------------------------------------------------------------
// Mode declarations: `:- mode append(in, in, out) is det.`
// ---------------------------------------------------------------------

modeDefn
    : NAME ('(' modeArgList? ')')? ('=' mode_)? ('is' determinism)? # modeRuleDefn
    | NAME '==' mode_                                                # modeEquivalence
    ;

modeArgList
    : mode_ (',' mode_)*
    ;

mode_
    : 'in' ('(' mode_ (',' mode_)* ')')?       # inMode
    | 'out' ('(' mode_ (',' mode_)* ')')?      # outMode
    | 'di'                                     # diMode
    | 'uo'                                     # uoMode
    | 'mdi'                                    # mdiMode
    | 'muo'                                    # muoMode
    | VARIABLE                                 # modeVar
    | NAME ('(' mode_ (',' mode_)* ')')?       # modeCtor
    ;

determinism
    : 'det'
    | 'semidet'
    | 'nondet'
    | 'multi'
    | 'cc_nondet'
    | 'cc_multi'
    | 'failure'
    | 'erroneous'
    ;

// ---------------------------------------------------------------------
// Predicate / function declarations
// ---------------------------------------------------------------------

predDecl
    : qualifiedName ('(' predArgList? ')')? ('is' determinism)?
    ;

funcDecl
    : qualifiedName ('(' predArgList? ')')? '=' predArg ('is' determinism)?
    ;

predArgList
    : predArg (',' predArg)*
    ;

predArg
    : type_ ('::' mode_)?
    ;

// ---------------------------------------------------------------------
// Goals (clause bodies / directive bodies)
// ---------------------------------------------------------------------

goal
    : '(' 'if' goal 'then' goal 'else' goal ')' # ifThenElseGoal
    | '(' goal ')'                               # parenGoal
    | 'not' goal                                 # notGoal
    | '\\+' goal                                 # negGoal
    | ('some' | 'all') '[' varList ']' goal      # quantGoal
    | <assoc = right> goal '->' goal             # implicationGoal
    | goal ';' goal                              # disjunctionGoal
    | goal ',' goal                              # conjunctionGoal
    | term                                        # termGoal
    ;

varList
    : VARIABLE (',' VARIABLE)*
    ;

// ---------------------------------------------------------------------
// Terms
// ---------------------------------------------------------------------

term
    : VARIABLE                              # variableTerm
    | STATEVAR                              # stateVarTerm
    | '(' term ')'                          # parenTerm
    | '-'? INTEGER                          # integerTerm
    | '-'? FLOAT                            # floatTerm
    | STRING                                # stringTerm
    | '[' ']'                               # emptyListTerm
    | '[' listItems ']'                     # listTerm
    | qualifiedName '(' argList ')'         # compoundTerm
    | <assoc = right> term binOp term       # binaryOpTerm
    | unOp term                             # unaryOpTerm
    | qualifiedName                         # atomTerm
    ;

listItems
    : term (',' term)* ('|' term)?
    ;

argList
    : term (',' term)*
    ;

binOp
    : '=' | '\\=' | '==' | '\\==' | '<' | '>' | '=<' | '>=' | 'is' | '+' | '-' | '*' | '/' | '//' | 'mod' | 'rem' | 'div'
    | '^' | '@<' | '@=<' | '@>' | '@>=' | '::' | '++'
    ;

unOp
    : '-'
    | '\\'
    ;

// ---------------------------------------------------------------------
// Lexer
// ---------------------------------------------------------------------

// Variables (and type variables) start with an uppercase letter or underscore.
VARIABLE
    : [A-Z_] [a-zA-Z0-9_]*
    ;

// Mercury state-variable notation: !X, !.X (current value), !:X (new value).
STATEVAR
    : '!' [.:]? [A-Z_] [a-zA-Z0-9_]*
    ;

// Atoms / functors / module components start with a lowercase letter.
NAME
    : [a-z] [a-zA-Z0-9_]*
    ;

INTEGER
    : [0-9]+
    ;

FLOAT
    : [0-9]+ '.' [0-9]+ ([eE] [+-]? [0-9]+)?
    ;

STRING
    : '"' (ESCAPE | ~["\\])* '"'
    ;

fragment ESCAPE
    : '\\' .
    ;

// A '.' followed by layout (or EOF) ends a clause/directive. A '.' that is
// immediately followed by another name character is module-qualification
// (e.g. `io.write_string`) and is instead matched as a plain '.' token by
// the implicit literal used in qualifiedName.
END
    : '.' ([ \t\r\n] | EOF)
    ;

WS
    : [ \t\r\n]+ -> skip
    ;

COMMENT
    : '%' ~[\r\n]* -> channel(HIDDEN)
    ;

BLOCK_COMMENT
    : '/*' .*? '*/' -> channel(HIDDEN)
    ;
