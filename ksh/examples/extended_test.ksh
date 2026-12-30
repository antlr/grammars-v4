#!/bin/ksh
# ksh `[[ ... ]]` extended test command.
file=/etc/passwd
if [[ -f $file && -r $file ]]; then
    print "readable file"
fi

[[ $file == /etc/* ]] && print "matched pattern"
