#!/bin/bash
# while and until loops.
COUNT=0
while [ "$COUNT" -lt 5 ]
do
    echo "$COUNT"
    COUNT=$((COUNT + 1))
done

until [ "$COUNT" -eq 0 ]
do
    COUNT=$((COUNT - 1))
    echo "$COUNT"
done
