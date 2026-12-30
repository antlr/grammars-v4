#!/usr/bin/env python3
"""Read, normalize, and incrementally update the two performance reports."""

import argparse
import re
from pathlib import Path

ROOT = Path(__file__).resolve().parent
LEGACY = {
    "TTC": "TTCSharp", "TT*": "TTAllStar", "TTR": "TTOphiRust",
    "TTJ": "TTJava", "TTD": "TTDart", "TTG": "TTGo",
    "PRC": "PRCSharp", "PR*": "PRAllStar", "PRR": "PROphiRust",
    "PRJ": "PRJava", "PRD": "PRDart", "PRG": "PRGo",
}


def cells(line):
    return [part.strip() for part in line.strip().strip("|").split("|")]


def row(parts):
    return "| " + " | ".join(parts) + " |\n"


def load_report(path):
    lines = path.read_text(encoding="utf-8").splitlines(keepends=True)
    commit = re.search(r"(?m)^Git commit: `([^`]+)`", "".join(lines))
    if not commit:
        raise ValueError(f"{path}: missing Git commit")
    try:
        start = lines.index("### Results\n") + 2
    except ValueError as exc:
        raise ValueError(f"{path}: missing Results table") from exc
    headers = cells(lines[start])
    data_start = start + 2
    data_end = data_start
    while data_end < len(lines) and lines[data_end].startswith("|"):
        data_end += 1
    data = [cells(line) for line in lines[data_start:data_end]]
    if any(len(item) != len(headers) for item in data):
        raise ValueError(f"{path}: inconsistent Results table width")
    return lines, commit.group(1), start, data_start, data_end, headers, data


def normalize_label(label):
    for old, new in LEGACY.items():
        label = re.sub(r"(?<![A-Za-z0-9])" + re.escape(old) + r"(?=`|\s|$)", new, label)
    return label


def update(path, targets, values, head, write):
    lines, commit, start, data_start, data_end, headers, data = load_report(path)
    kind = "TT" if path.name == "perf1.md" else "PR"
    headers = [normalize_label(h) for h in headers]
    lines = [normalize_label(line) if line.startswith("| `") else line for line in lines]
    existing = {h.split()[0]: i for i, h in enumerate(headers)}
    for target in targets:
        column = kind + target
        if column not in existing:
            headers.append(f"{column} ({'s' if kind == 'TT' else 't/s'})")
            existing[column] = len(headers) - 1
            for item in data:
                item.append("n.a.")
            key = f"| `{column}` | **{'Total time' if kind == 'TT' else 'Parse rate'}, {target}** — `n.a.` when the target is unavailable or generation, build, or parse fails |\n"
            key_at = lines.index("### Results\n")
            lines.insert(key_at - 1, key)
            start += 1
            data_start += 1
            data_end += 1
    by_grammar = {item[1]: item for item in data}
    if len(by_grammar) != len(data):
        raise ValueError(f"{path}: duplicate grammar rows")
    for (grammar, target), pair in values.items():
        if grammar not in by_grammar:
            raise ValueError(f"{path}: unknown grammar {grammar}")
        by_grammar[grammar][existing[kind + target]] = pair[0 if kind == "TT" else 1]
    lines[start] = row(headers)
    lines[start + 1] = row(["---"] * len(headers))
    lines[data_start:data_end] = [row(item) for item in data]
    if write and head:
        provenance = re.search(r"(?m)^Incremental target commits: (.*)$", "".join(lines))
        known = {}
        if provenance:
            known = dict(re.findall(r"([A-Za-z][A-Za-z0-9]*)=([0-9a-f]+)", provenance.group(1)))
        known.update({target: head for target in targets})
        new_line = "Incremental target commits: " + "; ".join(
            f"{target}={value}" for target, value in sorted(known.items())) + "\n"
        if provenance:
            lines = [new_line if line.startswith("Incremental target commits: ") else line for line in lines]
        else:
            tag_index = next(i for i, line in enumerate(lines) if line.startswith("Git tag: "))
            lines.insert(tag_index + 2, new_line + "\n")
    if write or targets:
        path.write_text("".join(lines), encoding="utf-8")
    return commit, {item[1]: item[3] for item in data}


def add_left_factorable(path, values, head):
    lines, _, start, data_start, data_end, headers, data = load_report(path)
    column = "Left-Factorable"
    if column not in headers:
        index = headers.index("Ambiguities") + 1
        headers.insert(index, column)
        for item in data:
            item.insert(index, "n.a.")
    index = headers.index(column)
    for item in data:
        item[index] = values[item[1]]
    lines[start] = row(headers)
    lines[start + 1] = row(["---"] * len(headers))
    lines[data_start:data_end] = [row(item) for item in data]
    if not any(line.startswith("| `Left-Factorable` |") for line in lines):
        key_at = next(i for i, line in enumerate(lines)
                      if line.startswith("| `Ambiguities` |"))
        lines.insert(key_at + 1,
                     "| `Left-Factorable` | `yes` if factor-common-ends.xq changes a .g4 file; `no` if none changes; `n.a.` if the check fails |\n")
    provenance = f"Left-Factorable checked at commit: `{head}`\n"
    if any(line.startswith("Left-Factorable checked at commit:") for line in lines):
        lines = [provenance if line.startswith("Left-Factorable checked at commit:")
                 else line for line in lines]
    else:
        tag_index = next(i for i, line in enumerate(lines)
                         if line.startswith("Git tag: "))
        lines.insert(tag_index + 2, provenance + "\n")
    path.write_text("".join(lines), encoding="utf-8")


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("mode", choices=("list", "normalize", "merge", "factorable"))
    parser.add_argument("targets", nargs="*")
    parser.add_argument("--values", type=Path)
    parser.add_argument("--head")
    args = parser.parse_args()
    reports = [ROOT / "perf1.md", ROOT / "perf2.md"]
    loaded = [load_report(path) for path in reports]
    if loaded[0][1] != loaded[1][1]:
        parser.error("perf1.md and perf2.md have different baseline commits")
    grammars = [item[1] for item in loaded[0][6]]
    if grammars != [item[1] for item in loaded[1][6]]:
        parser.error("perf1.md and perf2.md have different grammar rows")
    if args.mode == "list":
        print(f"COMMIT\t{loaded[0][1]}")
        for item in loaded[0][6]:
            print(f"{item[1]}\t{item[3]}")
        return
    if args.mode == "factorable":
        if not args.values or not args.head:
            parser.error("factorable requires --values and --head")
        factorable = {}
        for line in args.values.read_text(encoding="utf-8").splitlines():
            grammar, answer = line.split("\t")
            if grammar in factorable or answer not in {"yes", "no", "n.a."}:
                parser.error(f"invalid left-factorable result: {line}")
            factorable[grammar] = answer
        if factorable.keys() != set(grammars):
            parser.error("left-factorable results must cover every report row")
        for path in reports:
            add_left_factorable(path, factorable, args.head)
        return
    values = {}
    if args.mode == "merge":
        if not args.values or not args.head:
            parser.error("merge requires --values and --head")
        for line in args.values.read_text(encoding="utf-8").splitlines():
            grammar, target, tt, pr = line.split("\t")
            if target not in args.targets:
                parser.error(f"unexpected target {target}")
            if (grammar, target) in values:
                parser.error(f"duplicate measurement for {grammar}/{target}")
            values[(grammar, target)] = (tt, pr)
        expected = {(grammar, target) for grammar in grammars for target in args.targets}
        if values.keys() != expected:
            missing = sorted(expected - values.keys())
            extra = sorted(values.keys() - expected)
            parser.error(f"incomplete measurements; missing={missing[:3]}, extra={extra[:3]}")
    for path in reports:
        update(path, args.targets, values, args.head, True)


if __name__ == "__main__":
    main()
