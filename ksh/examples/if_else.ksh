#!/bin/ksh
if [ -f /etc/passwd ]; then
    print "found it"
elif [ -d /etc ]; then
    print "dir only"
else
    print "nope"
fi
