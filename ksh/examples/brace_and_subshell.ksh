#!/bin/ksh
{
    print "in a brace group"
    print "shares the parent shell"
}

(
    cd /tmp
    print "in a subshell"
)

! grep nonexistent /etc/passwd
