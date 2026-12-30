#!/bin/ksh
cat /etc/passwd | grep root | wc -l > /tmp/count.txt
sort < /tmp/count.txt >> /tmp/sorted.txt
grep foo /tmp/sorted.txt 2>/dev/null
echo finished 2>&1 | cat
