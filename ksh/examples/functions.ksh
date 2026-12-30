#!/bin/ksh
# Both function-definition forms ksh accepts.
function greet
{
    print "Hello, $1!"
}

farewell() {
    print "Bye, $1!"
}

greet World
farewell World
