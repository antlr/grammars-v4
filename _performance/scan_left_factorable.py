#!/usr/bin/env python3
"""Classify the grammars already listed in the performance reports."""

import argparse
import os
import re
import shutil
import subprocess
import sys
from concurrent.futures import ThreadPoolExecutor, as_completed
from pathlib import Path

from update_perf_tables import load_report


ROOT = Path(__file__).resolve().parent
BASH = (str(Path(shutil.which("cygpath")).with_name("bash.exe"))
        if os.name == "nt" else "bash")


def bash_path(path):
    if os.name == "nt":
        return subprocess.check_output(["cygpath", "-u", str(path)],
                                       text=True).strip()
    return str(path)


def classify(grammar):
    command = [BASH, bash_path(ROOT / "check-left-factorable.sh"),
               bash_path(ROOT.parent / grammar), bash_path(ROOT / "factor-common-ends.xq")]
    result = subprocess.run(command, cwd=ROOT.parent, capture_output=True, text=True)
    answer = result.stdout.strip()
    if result.returncode or answer not in {"yes", "no"}:
        print(f"{grammar}: left-factorability check failed: {result.stderr.strip()}",
              file=sys.stderr, flush=True)
        return grammar, "n.a."
    print(f"{grammar}: Left-Factorable {answer}", flush=True)
    return grammar, answer


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--jobs", type=int, default=4)
    parser.add_argument("--resume-log", type=Path)
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    if args.jobs < 1:
        parser.error("--jobs must be positive")

    grammars = [item[1] for item in load_report(ROOT / "perf1.md")[6]]
    answers = {}
    if args.resume_log:
        for match in re.finditer(r"(?m)^(.+): Left-Factorable (yes|no)$",
                                 args.resume_log.read_text(encoding="utf-8")):
            if match.group(1) in grammars:
                answers[match.group(1)] = match.group(2)
    pending = [grammar for grammar in grammars if grammar not in answers]
    print(f"Checking {len(pending)} grammars with {args.jobs} workers; "
          f"reusing {len(answers)} results.", flush=True)
    with ThreadPoolExecutor(max_workers=args.jobs) as pool:
        futures = [pool.submit(classify, grammar) for grammar in pending]
        for future in as_completed(futures):
            grammar, answer = future.result()
            answers[grammar] = answer
    args.output.write_text("".join(f"{g}\t{answers[g]}\n" for g in grammars),
                           encoding="utf-8")


if __name__ == "__main__":
    main()
