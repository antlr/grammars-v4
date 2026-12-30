#!/bin/ksh
# ksh's `select` menu loop, not supported by the sibling bash grammar.
select color in red green blue quit
do
    print "you picked $color"
done
