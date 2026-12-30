#!/usr/bin/env bash
# Print yes if factor-common-ends.xq changes any .g4 file in a grammar directory.
set -euo pipefail

grammar_dir=$(cd "${1:?grammar directory required}" && pwd)
query=${2:?factor-common-ends.xq path required}
shopt -s nullglob
grammars=("$grammar_dir"/*.g4)
if (( ${#grammars[@]} == 0 )); then
    echo "No .g4 files in $grammar_dir" >&2
    exit 1
fi

# TRASH_STAGING_DIR permits testing against a local Trash build. Normal
# benchmark runs use the repository's restored `dotnet trash` tool.
trash_command() {
    if [[ -n "${TRASH_STAGING_DIR:-}" ]]; then
        local command=$1
        shift
        case "$command" in
            parse) command=trparse ;;
            xquery) command=trxquery ;;
            sponge) command=trsponge ;;
        esac
        dotnet "$TRASH_STAGING_DIR/$command/$command.dll" "$@"
    else
        dotnet trash "$@"
    fi
}

scratch=$(mktemp -d "${TMPDIR:-/tmp}/left-factorable.XXXXXXXX")
cleanup() {
    # trsponge writes only direct children for these basename input paths.
    rm -f -- "$scratch"/*.g4 "$scratch"/*.g4.errors
    rmdir -- "$scratch"
}
trap cleanup EXIT

(cd "$grammar_dir" && trash_command parse -t ANTLRv4 ./*.g4) \
    | trash_command xquery -q "$query" \
    | trash_command sponge -o "$scratch" -c

for source in "${grammars[@]}"; do
    name=${source##*/}
    rewritten="$scratch/$name"
    if [[ ! -f "$rewritten" || -s "$rewritten.errors" ]]; then
        echo "Cannot classify $source: missing rewrite or grammar parse error" >&2
        exit 1
    fi
    if ! cmp -s -- "$source" "$rewritten"; then
        echo yes
        exit 0
    fi
done
echo no
