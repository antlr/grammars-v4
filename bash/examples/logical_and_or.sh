#!/bin/bash
# && / || / ; / & operators, subshells, and negation.
mkdir -p build && cd build && echo "ready"
test -f config.txt || echo "missing config"
echo "one"; echo "two"
sleep 1 &
! grep "TODO" notes.txt
(cd /tmp && ls)
