#!/usr/bin/env bash
# Copy this file alongside test-tps.sh in ~/_performance and schedule it with cron.
# The caller can redirect stdout/stderr to a persistent log.
set -euo pipefail

script_dir=$(CDPATH= cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd -P)
cd "$script_dir"

# Cron starts with a small PATH; include common user-level tool locations.
export PATH="$HOME/bin:$HOME/.local/bin:$HOME/.dotnet/tools:$HOME/.cargo/bin:/usr/local/go/bin:/snap/bin:$PATH"
export GIT_TERMINAL_PROMPT=0

benchmark="$script_dir/test-tps.sh"
checkout="$script_dir/grammars-v4"
if [[ ! -f "$benchmark" ]]; then
    echo "Missing benchmark script: $benchmark" >&2
    exit 1
fi

# Do not let a later cron run remove a checkout while a benchmark is active.
if command -v flock >/dev/null 2>&1; then
    exec 9>"$script_dir/.run-test-tps.lock"
    if ! flock -n 9; then
        echo "A performance run is already active." >&2
        exit 1
    fi
fi

if [[ -e "$checkout" || -L "$checkout" ]]; then
    # Only remove the expected clone, never an unrelated directory or symlink.
    if [[ -L "$checkout" || ! -d "$checkout/.git" ]]; then
        echo "Refusing to remove non-clone path: $checkout" >&2
        exit 1
    fi
    rm -rf -- "$checkout"
fi

git clone https://github.com/antlr/grammars-v4.git "$checkout"
cd "$checkout"
bash "$benchmark"
