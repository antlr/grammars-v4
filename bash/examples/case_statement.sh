#!/bin/bash
# case/esac with multiple patterns per branch.
case "$1" in
    start|begin)
        echo "starting"
        ;;
    stop)
        echo "stopping"
        ;;
    *)
        echo "unknown command"
        ;;
esac
