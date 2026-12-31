/*
 [The "BSD licence"]
 Copyright (c) 2025 Tom Everett
 All rights reserved.

 Redistribution and use in source and binary forms, with or without
 modification, are permitted provided that the following conditions
 are met:
 1. Redistributions of source code must retain the above copyright
    notice, this list of conditions and the following disclaimer.
 2. Redistributions in binary form must reproduce the above copyright
    notice, this list of conditions and the following disclaimer in the
    documentation and/or other materials provided with the distribution.
 3. The name of the author may not be used to endorse or promote products
    derived from this software without specific prior written permission.

 THIS SOFTWARE IS PROVIDED BY THE AUTHOR ``AS IS'' AND ANY EXPRESS OR
 IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED WARRANTIES
 OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE DISCLAIMED.
 IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR ANY DIRECT, INDIRECT,
 INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT
 NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
 DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
 THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
 (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF
 THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
*/

// $antlr-format alignTrailingComments true, columnLimit 150, minEmptyLines 1, maxEmptyLinesToKeep 1, reflowComments false, useTab false
// $antlr-format allowShortRulesOnASingleLine false, allowShortBlocksOnASingleLine true, alignSemicolons hanging, alignColons hanging

grammar arnoldc;

program
    : method+ EOF
    ;

method
    : mainMethod
    | functionMethod
    ;

mainMethod
    : BEGIN_MAIN statement* END_MAIN
    ;

functionMethod
    : DECLARE_METHOD ID param* NON_VOID? statement* END_METHOD
    ;

param
    : PARAM ID
    ;

statement
    : declareStatement
    | assignFromCallStatement
    | assignStatement
    | printStatement
    | readStatement
    | ifStatement
    | whileStatement
    | returnStatement
    | callStatement
    ;

declareStatement
    : DECLARE_INT ID SET_INITIAL_VALUE operand
    ;

assignStatement
    : ASSIGN_VAR ID SET_VALUE operand (operator operand)* END_ASSIGN
    ;

assignFromCallStatement
    : ASSIGN_FROM_CALL ID callStatement
    ;

printStatement
    : PRINT (STRING | operand)
    ;

readStatement
    : READ_INPUT ID
    ;

ifStatement
    : IF operand statement* (ELSE statement*)? END_IF
    ;

whileStatement
    : WHILE operand statement* END_WHILE
    ;

callStatement
    : CALL_METHOD ID operand*
    ;

returnStatement
    : RETURN operand?
    ;

operator
    : PLUS
    | MINUS
    | MULT
    | DIV
    | MOD
    | EQ
    | GT
    | OR
    | AND
    ;

operand
    : NUMBER
    | ID
    | TRUE
    | FALSE
    ;

BEGIN_MAIN
    : 'IT\'S SHOWTIME'
    ;

END_MAIN
    : 'YOU HAVE BEEN TERMINATED'
    ;

DECLARE_METHOD
    : 'LISTEN TO ME VERY CAREFULLY'
    ;

PARAM
    : 'I NEED YOUR CLOTHES YOUR BOOTS AND YOUR MOTORCYCLE'
    ;

NON_VOID
    : 'GIVE THESE PEOPLE AIR'
    ;

END_METHOD
    : 'HASTA LA VISTA, BABY'
    ;

RETURN
    : 'I\'LL BE BACK'
    ;

CALL_METHOD
    : 'DO IT NOW'
    ;

ASSIGN_FROM_CALL
    : 'GET YOUR ASS TO MARS'
    ;

DECLARE_INT
    : 'HEY CHRISTMAS TREE'
    ;

SET_INITIAL_VALUE
    : 'YOU SET US UP'
    ;

PRINT
    : 'TALK TO THE HAND'
    ;

READ_INPUT
    : 'I WANT TO ASK YOU A BUNCH OF QUESTIONS AND I WANT TO HAVE THEM ANSWERED IMMEDIATELY'
    ;

ASSIGN_VAR
    : 'GET TO THE CHOPPER'
    ;

SET_VALUE
    : 'HERE IS MY INVITATION'
    ;

END_ASSIGN
    : 'ENOUGH TALK'
    ;

PLUS
    : 'GET UP'
    ;

MINUS
    : 'GET DOWN'
    ;

MULT
    : 'YOU\'RE FIRED'
    ;

DIV
    : 'HE HAD TO SPLIT'
    ;

MOD
    : 'I LET HIM GO'
    ;

EQ
    : 'YOU ARE NOT YOU YOU ARE ME'
    ;

GT
    : 'LET OFF SOME STEAM BENNET'
    ;

OR
    : 'CONSIDER THAT A DIVORCE'
    ;

AND
    : 'KNOCK KNOCK'
    ;

IF
    : 'BECAUSE I\'M GOING TO SAY PLEASE'
    ;

ELSE
    : 'BULLSHIT'
    ;

END_IF
    : 'YOU HAVE NO RESPECT FOR LOGIC'
    ;

WHILE
    : 'STICK AROUND'
    ;

END_WHILE
    : 'CHILL'
    ;

TRUE
    : '@NO PROBLEMO'
    ;

FALSE
    : '@I LIED'
    ;

STRING
    : '"' ~["\\]* '"'
    ;

NUMBER
    : '-'? [0-9]+
    ;

ID
    : [A-Za-z][A-Za-z0-9]*
    ;

EOL
    : [\r\n]+ -> skip
    ;

WS
    : [ \t]+ -> skip
    ;
