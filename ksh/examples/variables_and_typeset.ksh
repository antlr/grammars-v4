#!/bin/ksh
# Assignment, parameter expansion, and ksh's `typeset` family of
# declaration builtins (parsed as ordinary simple commands).
NAME=world
typeset -i COUNT=0
typeset -r READONLY_VAL=42
integer TOTAL=0
print "Hello, $NAME!"
print "COUNT is ${COUNT}"
echo "$1 $@ $# $? $$ $!"
