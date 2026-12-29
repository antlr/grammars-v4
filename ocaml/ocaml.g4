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

/*
* https://v2.ocaml.org/manual/language.html
*/
grammar ocaml;

main
   : structureItem* EOF
   ;

structureItem
   : letDefinition SEMISEMI?
   | typeDefinition SEMISEMI?
   | exceptionDefinition SEMISEMI?
   | moduleDefinition SEMISEMI?
   | moduleTypeDefinition SEMISEMI?
   | openDirective SEMISEMI?
   | expr SEMISEMI?
   ;

letDefinition
   : 'let' 'rec'? letBinding ('and' letBinding)*
   ;

letBinding
   : pattern parameter* (':' typeExpr)? '=' expr
   ;

parameter
   : pattern
   ;

openDirective
   : 'open' modulePath
   ;

modulePath
   : UIDENT ('.' UIDENT)*
   ;

exceptionDefinition
   : 'exception' UIDENT ('of' typeExpr)?
   ;

typeDefinition
   : 'type' typeBinding ('and' typeBinding)*
   ;

typeBinding
   : typeParams? LIDENT ('=' typeRepresentation)?
   ;

typeParams
   : TYVAR
   | '(' TYVAR (',' TYVAR)* ')'
   ;

typeRepresentation
   : typeExpr
   | variantDefinition
   | recordDefinition
   ;

variantDefinition
   : '|'? constructorDecl ('|' constructorDecl)*
   ;

constructorDecl
   : UIDENT ('of' typeExpr)?
   ;

recordDefinition
   : '{' fieldDecl (';' fieldDecl)* ';'? '}'
   ;

fieldDecl
   : 'mutable'? LIDENT ':' typeExpr
   ;

typeExpr
   : typeExpr '->' typeExpr
   | typeExpr '*' typeExpr
   | typeExpr typeConstrPath
   | '(' typeExpr (',' typeExpr)* ')' typeConstrPath
   | '(' typeExpr ')'
   | TYVAR
   | typeConstrPath
   ;

typeConstrPath
   : (UIDENT '.')* LIDENT
   ;

moduleDefinition
   : 'module' UIDENT functorParam* ('=' moduleExpr)?
   ;

functorParam
   : '(' UIDENT ':' moduleTypeExpr ')'
   ;

moduleTypeDefinition
   : 'module' 'type' (LIDENT | UIDENT) '=' moduleTypeExpr
   ;

moduleExpr
   : 'struct' structureItem* 'end'
   | modulePath
   | moduleExpr '(' moduleExpr ')'
   | '(' moduleExpr ':' moduleTypeExpr ')'
   ;

moduleTypeExpr
   : 'sig' signatureItem* 'end'
   | LIDENT
   | UIDENT
   | modulePath
   ;

signatureItem
   : 'val' LIDENT ':' typeExpr SEMISEMI?
   | typeDefinition SEMISEMI?
   | exceptionDefinition SEMISEMI?
   | 'module' UIDENT ':' moduleTypeExpr SEMISEMI?
   | openDirective SEMISEMI?
   ;

expr
   : atom                                                            # atomExpr
   | expr atom                                                       # applyExpr
   | 'not' expr                                                      # notExpr
   | op = ('-' | '-.') expr                                          # negExpr
   | '!' expr                                                        # derefExpr
   | expr op = ('*' | '/' | 'mod' | '*.' | '/.') expr                 # mulExpr
   | expr op = ('+' | '-' | '+.' | '-.') expr                         # addExpr
   | expr '::' expr                                                   # consExpr
   | expr '@' expr                                                    # appendExpr
   | expr '^' expr                                                    # concatExpr
   | expr op = ('=' | '<>' | '<' | '>' | '<=' | '>=' | '==' | '!=') expr # compareExpr
   | expr '&&' expr                                                   # andExpr
   | expr '||' expr                                                   # orExpr
   | expr ',' expr                                                    # tupleExpr
   | expr op = (':=' | '<-') expr                                     # assignExpr
   | expr '.' fieldPath                                               # fieldAccessExpr
   | 'if' expr 'then' expr ('else' expr)?                             # ifExpr
   | 'fun' parameter+ '->' expr                                       # funExpr
   | 'function' '|'? matchCase ('|' matchCase)*                      # functionExpr
   | 'match' expr 'with' '|'? matchCase ('|' matchCase)*             # matchExpr
   | 'try' expr 'with' '|'? matchCase ('|' matchCase)*               # tryExpr
   | 'let' 'rec'? letBinding ('and' letBinding)* 'in' expr            # letInExpr
   | expr ';' expr                                                    # seqExpr
   ;

matchCase
   : pattern ('when' expr)? '->' expr
   ;

atom
   : LIDENT
   | typeConstrPath
   | constrPath
   | constant
   | '(' expr ')'
   | '(' expr ':' typeExpr ')'
   | '(' ')'
   | 'begin' expr 'end'
   | '[' (expr (';' expr)* ';'?)? ']'
   | '[|' (expr (';' expr)* ';'?)? '|]'
   | '{' fieldExpr (';' fieldExpr)* ';'? '}'
   | '{' expr 'with' fieldExpr (';' fieldExpr)* ';'? '}'
   ;

fieldExpr
   : fieldPath '=' expr
   ;

fieldPath
   : (UIDENT '.')* LIDENT
   ;

constrPath
   : (UIDENT '.')* UIDENT
   ;

pattern
   : '_'                                                              # wildcardPattern
   | LIDENT                                                           # varPattern
   | UIDENT pattern?                                                  # constrPattern
   | constant                                                         # constPattern
   | '(' pattern ')'                                                  # parenPattern
   | '(' pattern ':' typeExpr ')'                                     # typedPattern
   | '(' pattern (',' pattern)+ ')'                                   # tuplePattern
   | '[' (pattern (';' pattern)* ';'?)? ']'                           # listPattern
   | '{' fieldPattern (';' fieldPattern)* ';'? '}'                    # recordPattern
   | pattern '::' pattern                                             # consPattern
   | pattern ',' pattern                                              # bareTuplePattern
   | pattern '|' pattern                                              # orPattern
   | pattern 'as' LIDENT                                              # asPattern
   ;

fieldPattern
   : fieldPath '=' pattern
   ;

constant
   : INT
   | FLOAT
   | CHAR
   | STRING
   | 'true'
   | 'false'
   | '[' ']'
   | '(' ')'
   ;

SEMISEMI
   : ';' ';'
   ;

LIDENT
   : [a-z_] [a-zA-Z0-9_']*
   ;

UIDENT
   : [A-Z] [a-zA-Z0-9_']*
   ;

TYVAR
   : '\'' [a-zA-Z_] [a-zA-Z0-9_']*
   ;

INT
   : DIGIT (DIGIT | '_')*
   | '0' [xX] HEXDIGIT (HEXDIGIT | '_')*
   | '0' [oO] OCTDIGIT (OCTDIGIT | '_')*
   | '0' [bB] BINDIGIT (BINDIGIT | '_')*
   ;

FLOAT
   : DIGIT (DIGIT | '_')* '.' (DIGIT | '_')* EXPONENT?
   | DIGIT (DIGIT | '_')* EXPONENT
   ;

fragment EXPONENT
   : [eE] [+-]? DIGIT (DIGIT | '_')*
   ;

fragment DIGIT
   : [0-9]
   ;

fragment HEXDIGIT
   : [0-9a-fA-F]
   ;

fragment OCTDIGIT
   : [0-7]
   ;

fragment BINDIGIT
   : [0-1]
   ;

CHAR
   : '\'' (~['\\] | '\\' .) '\''
   ;

STRING
   : '"' (~["\\] | '\\' .)* '"'
   ;

COMMENT
   : '(*' (COMMENT | .)*? '*)' -> skip
   ;

WS
   : [ \t\r\n]+ -> skip
   ;
