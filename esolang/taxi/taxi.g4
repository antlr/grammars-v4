/*
 [The "BSD licence"]
 Copyright (c) 2026 Tom Everett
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

// A syntax grammar for Taxi (https://esolangs.org/wiki/Taxi,
// https://bigzaphod.github.io/Taxi/). A Taxi program is a sequence of
// sentences, each ending in a period, that drive a taxicab between named
// locations on a fixed map. Passengers (numbers or strings) are declared as
// waiting at a location, picked up, and automatically dropped off (with
// side effects such as printing, arithmetic, or string manipulation
// depending on the destination) when the cab arrives there. Labels and
// comments share the same bracketed-text syntax, and "Switch to plan"
// sentences provide unconditional and conditional (the closest thing Taxi
// has to a loop) jumps between labels. This grammar only recognizes the
// structural/lexical syntax described on those two pages; it does not
// implement the runtime semantics of any destination.

grammar taxi;

program
    : statement* EOF
    ;

statement
    : labelOrComment
    | waitingStatement
    | goToStatement
    | pickupStatement
    | switchStatement
    ;

labelOrComment
    : BRACKET_TEXT
    ;

waitingStatement
    : value IS WAITING AT location PERIOD
    ;

goToStatement
    : GO TO location COLON routeStep (COMMA? routeStep)* PERIOD
    ;

routeStep
    : direction
    | turn
    ;

direction
    : NORTH
    | SOUTH
    | EAST
    | WEST
    ;

turn
    : ORDINAL (LEFT | RIGHT)
    ;

pickupStatement
    : PICKUP (A | ANOTHER) PASSENGER GOING TO location PERIOD
    ;

switchStatement
    : SWITCH TO PLAN STRING (IF NO ONE IS WAITING)? PERIOD
    ;

value
    : NUMBER
    | STRING
    ;

location
    : locationWord+
    ;

locationWord
    : WORD
    | GO
    | TO
    | IS
    | WAITING
    | AT
    | PICKUP
    | ANOTHER
    | A
    | PASSENGER
    | GOING
    | SWITCH
    | PLAN
    | IF
    | NO
    | ONE
    | NORTH
    | SOUTH
    | EAST
    | WEST
    | LEFT
    | RIGHT
    ;

GO
    : 'Go'
    ;

TO
    : 'to'
    ;

IS
    : 'is'
    ;

WAITING
    : 'waiting'
    ;

AT
    : 'at'
    ;

PICKUP
    : 'Pickup'
    ;

ANOTHER
    : 'another'
    ;

A
    : 'a'
    ;

PASSENGER
    : 'passenger'
    ;

GOING
    : 'going'
    ;

SWITCH
    : 'Switch'
    ;

PLAN
    : 'plan'
    ;

IF
    : 'if'
    ;

NO
    : 'no'
    ;

ONE
    : 'one'
    ;

NORTH
    : 'north'
    ;

SOUTH
    : 'south'
    ;

EAST
    : 'east'
    ;

WEST
    : 'west'
    ;

LEFT
    : 'left'
    ;

RIGHT
    : 'right'
    ;

COLON
    : ':'
    ;

COMMA
    : ','
    ;

PERIOD
    : '.'
    ;

ORDINAL
    : [0-9]+ ('st' | 'nd' | 'rd' | 'th')
    ;

NUMBER
    : [0-9]+ ('.' [0-9]+)?
    ;

STRING
    : '"' ('\\' . | ~["\\])* '"'
    ;

WORD
    : [A-Za-z]+ ('\'' [A-Za-z]+)?
    ;

BRACKET_TEXT
    : '[' ~[\]]* ']'
    ;

WS
    : [ \t]+ -> skip
    ;

EOL
    : [\r\n]+ -> skip
    ;
