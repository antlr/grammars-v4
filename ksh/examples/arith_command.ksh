#!/bin/ksh
# ksh/POSIX `((...))` arithmetic command, distinct from `$((...))`
# arithmetic expansion.
typeset -i i=0
((i = i + 1))
((i += 10))
if ((i > 5)); then
    print "big: $i"
fi
