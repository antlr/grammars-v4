#!/bin/ksh
typeset -i n=0
while [ $n -lt 5 ]
do
    print "n=$n"
    n=$((n+1))
done

until [ $n -ge 10 ]; do
    n=$((n+1))
done
