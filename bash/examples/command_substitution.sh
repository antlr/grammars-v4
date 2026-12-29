#!/bin/bash
# Command substitution, both forms, and arithmetic expansion.
FILES=$(ls -1)
echo "$FILES"

TODAY=`date +%Y-%m-%d`
echo "$TODAY"

TOTAL=$((1 + 2 * 3))
echo "$TOTAL"
