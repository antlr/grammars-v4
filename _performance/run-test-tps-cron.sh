#!/usr/bin/env bash
# Run this tracked script from cron inside an existing grammars-v4 clone.
set -euo pipefail

script_dir=$(CDPATH= cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd -P)
repo_root=$(CDPATH= cd -- "$script_dir/.." && pwd -P)
runner="$script_dir/$(basename -- "${BASH_SOURCE[0]}")"
git_prefix=$(git -C "$repo_root" rev-parse --show-prefix)
if [[ -n "$git_prefix" || ! -f "$script_dir/test-tps.sh" ]]; then
    echo "Expected a grammars-v4 clone with _performance/test-tps.sh: $repo_root" >&2
    exit 1
fi

# Cron usually supplies a minimal PATH.
export PATH="$HOME/bin:$HOME/.local/bin:$HOME/.dotnet/tools:$HOME/.cargo/bin:/usr/local/go/bin:/snap/bin:$PATH"
export GIT_TERMINAL_PROMPT=0

case "${1:-}" in
    "")
        # flock keeps the lock while this script refreshes and restarts itself.
        git_dir=$(git -C "$repo_root" rev-parse --absolute-git-dir)
        exec flock -n "$git_dir/run-test-tps-cron.lock" bash "$runner" --refresh
        ;;
    --refresh)
        cd "$repo_root"
        git reset --hard
        git clean -f
        git fetch
        git pull
        exec bash "$runner" --run
        ;;
    --run)
        bash "$script_dir/test-tps.sh"
        exec bash "$script_dir/create-performance-pr.sh"
        ;;
    *)
        echo "Usage: bash $runner" >&2
        exit 2
        ;;
esac

