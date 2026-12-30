#!/bin/bash
# Nested control structures and quoting edge cases in one script.
for num in 1 2 3; do
    if [ "$num" -eq 2 ]; then
        echo "found two"
    else
        echo "num is $num"
    fi
done

i=0
while [ "$i" -lt 3 ]; do
    case "$i" in
        0) echo "zero" ;;
        1) echo "one" ;;
        *) echo "other" ;;
    esac
    i=$((i + 1))
done

echo 'single quoted: no $expansion here'
echo "double quoted: $HOME and ${USER}"
