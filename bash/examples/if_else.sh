#!/bin/bash
# if/elif/else/fi with a command list condition.
if [ -f "$1" ]; then
    echo "file exists"
elif [ -d "$1" ]; then
    echo "directory exists"
else
    echo "not found"
fi
