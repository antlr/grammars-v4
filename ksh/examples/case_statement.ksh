#!/bin/ksh
fruit=apple
case $fruit in
    apple|pear)
        print "pome fruit"
        ;;
    banana)
        print "tropical"
        ;;
    *)
        print "unknown"
        ;;
esac
