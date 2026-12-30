#!/bin/ksh
today=$(date +%Y-%m-%d)
legacy=`whoami`
print "today is $today, user is $legacy"
print "home dir: ${HOME}"
