#!/bin/ksh
for host in alpha beta gamma
do
    if [[ $host == alpha ]]; then
        print "primary: $host"
    else
        case $host in
            beta)
                print "secondary: $host"
                ;;
            *)
                print "other: $host"
                ;;
        esac
    fi
done
