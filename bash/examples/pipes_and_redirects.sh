#!/bin/bash
# Pipelines and file redirections.
cat file.txt | grep "pattern" | sort > output.txt
echo "done" >> log.txt
grep "error" input.txt 2>error.log
sort < unsorted.txt > sorted.txt
ls nonexistent 2>&1 > combined.log
