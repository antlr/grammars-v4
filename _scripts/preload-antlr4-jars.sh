#!/usr/bin/env bash
# Cache the ANTLR tool versions used by grammar builds before parallel testing.
set -u

for version in 4.13.1 4.13.2; do
    loaded=false
    for attempt in 1 2 3; do
        echo "Preloading ANTLR $version (attempt $attempt/3)"
        if antlr4 -v "$version"; then
            loaded=true
            break
        fi
        if (( attempt < 3 )); then
            echo "ANTLR $version preload failed; retrying in 20 seconds." >&2
            sleep 20
        fi
    done
    if [[ "$loaded" != true ]]; then
        echo "Failed to preload ANTLR $version after 3 attempts." >&2
        exit 1
    fi
done
