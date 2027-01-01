#!/bin/bash
# for loop over a literal word list.
for color in red green blue
do
    echo "color: $color"
done

for file in *.txt
do
    cat "$file"
done
