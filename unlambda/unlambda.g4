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
* http://www.madore.org/~david/programs/unlambda/#what_is
*/

/*
* https://esolangs.org/wiki/Unlambda
*/
grammar unlambda;

prog
   : function+ EOF
   ;
   // In Unlambda, every multi-argument primitive (k, s, d, c, ...) is a single,
   
   // atomic term; application is always explicit via the backtick operator,
   
   // which applies its first function argument to its second.
   
function
   : apply
   | identity
   | void_
   | call
   | delay
   | constant
   | substitution
   | print
   | carriage_return
   | exit
   | read
   ;

apply
   : '`' function function
   ;

constant
   : CONSTANT
   ;

substitution
   : SUBSTITUTION
   ;

identity
   : IDENTITY
   ;

void_
   : VOID_
   ;

call
   : CALL
   ;

delay
   : DELAY
   ;

print
   : PRINTCHAR
   ;

carriage_return
   : CARRIAGE_RETURN
   ;

exit
   : EXIT
   ;

read
   : READ
   ;

IDENTITY
   : 'i'
   ;

VOID_
   : 'v'
   ;

CALL
   : 'c'
   ;

DELAY
   : 'd'
   ;

CONSTANT
   : 'k'
   ;

SUBSTITUTION
   : 's'
   ;

CARRIAGE_RETURN
   : 'r'
   ;

EXIT
   : 'e'
   ;

READ
   : '@'
   ;

PRINTCHAR
   : '.' .
   ;

WS
   : [ \t\r\n] -> skip
   ;

COMMENT
   : '#' ~[\r\n]* -> skip
   ;

