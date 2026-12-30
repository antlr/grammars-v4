---
name: grammars-lint
description: Use this skill to lint the whole grammars-v4 repo (or specific grammar directories) for structural problems that are easy to miss by eyeballing files — a directory missing or with an invalid desc.xml, a grammar directory that isn't actually reachable from the root pom.xml's <module> tree (so `mvn clean test` silently skips it), a start rule that doesn't end in EOF, and a pom.xml whose <module> entries aren't in alphabetical order. Trigger on phrases like "lint the grammars", "run grammars-lint", "check all grammars are registered", "find grammars missing desc.xml", "which start rules are missing EOF", or "are the pom.xml modules alphabetical".
---

# grammars-lint

A one-shot audit across every grammar directory in this repo, covering three of the
checks from `add-new-grammar` (desc.xml validity, pom.xml registration, start-rule
EOF) but run in bulk instead of one grammar at a time, plus a repo-wide check that
every pom.xml's `<module>` list is alphabetical. Use this when the request is about
repo-wide hygiene rather than finishing a single new grammar.

## Running it

```sh
cd /Users/tom/projects/grammars-v4
python3 .claude/skills/grammars-lint/scripts/lint.py
```

With no arguments it checks every directory reachable from the root `pom.xml`'s
`<module>` tree (including modules declared by aggregator/parent poms, e.g.
`ada/pom.xml` listing `ada2012`, `ada2005`, ...), plus — in reverse — any directory
anywhere in the repo that has a `desc.xml` but isn't reachable from that tree at all
(a grammar nobody wired up). Pass one or more directory paths as arguments to check
only those:

```sh
python3 .claude/skills/grammars-lint/scripts/lint.py natural csharp/v8-spec
```

It exits non-zero if it found any `ERROR` line. `WARN` lines are informational (e.g.
no `pom.xml` at all, so the EOF check couldn't run) and don't affect the exit code.

## What it checks, per directory

1. **desc.xml** exists, is well-formed XML, has root element `<desc>`, and has a
   non-empty `<targets>` list.
2. **Registration**: the directory is reachable by walking `<module>` entries
   starting at the root `pom.xml`, descending into any aggregator pom
   (`<packaging>pom</packaging>`) and resolving its own `<module>` list relative to
   its own directory. A leaf grammar directory with a `pom.xml`/`desc.xml` that
   isn't reachable this way is flagged — it exists in the repo but `mvn clean test`
   from the root will never touch it.
3. **Start rule ends in EOF**: reads `<entryPoint>` from the directory's own
   `pom.xml`, finds that rule in every `*.g4` file directly in the directory (a
   directory can have more than one grammar file defining a rule of the same name,
   e.g. `cpp/CPP14Parser.g4` vs `cpp/CPP20Parser.g4`), and checks the rule's last
   alternative ends with the `EOF` token (after stripping comments, string literals,
   action/predicate blocks, and any trailing `# Label`). This is a text-based
   heuristic, not a real ANTLR parse — see below before treating a report as gospel.

This last check runs once per pom.xml, not per module directory, and is printed
under that pom.xml's own path (e.g. `[pom.xml]` for the root, `[ada/pom.xml]` for an
aggregator) rather than under a module directory's name:

4. **`<module>` order**: for the root `pom.xml` and every aggregator sub-pom
   reachable from it, checks that its own `<module>` entries are listed in
   case-insensitive alphabetical order, reporting the first out-of-order entry
   found.

## Triage, not auto-fix

This script only reports; it does not edit anything. For each `ERROR`:

- **Missing/invalid desc.xml** — see `add-new-grammar` step 5. Copy the standard
  `<targets>` list from a neighboring grammar rather than inventing a shorter one.
- **Not reachable from root pom.xml** — check whether the directory is a genuinely
  new/unfinished grammar (add a `<module>` entry, in alphabetical position, to the
  right `pom.xml` — root or the relevant aggregator) or stale scaffolding that
  should be removed. Don't assume every finding is "add a module line" — a few are
  parked/half-finished grammars (e.g. no `pom.xml` at all yet).
- **Start rule not ending in EOF** — confirm by reading the actual rule in the `.g4`
  file before changing anything; the heuristic strips a lot but can still misread a
  genuinely unusual rule shape. Decide with the user whether to add `EOF` to the
  rule or whether it's deliberately a sub-grammar entry point that's expected not to
  consume the whole input.
- **`<module>` list not alphabetical** — don't reflexively re-sort the list. Some
  module names encode versions (`java8`/`java20`/`java27`, `ada2005`/`ada2012`/
  `ada83`) where the existing order is deliberately numeric rather than
  lexicographic; check with the user before reordering those. A genuinely
  out-of-place entry (e.g. a new module appended at the end instead of inserted in
  place) is safe to move.

## Known heuristic limits

- Only `*.g4` files directly inside the module directory are scanned for the
  `entryPoint` rule (not a nested target subdirectory); a grammar with no `.g4`
  files there logs a `WARN` and skips the EOF check instead of erroring.
- The "last alternative ends with EOF" check only looks at top-level `|`
  alternation text, not nested `(...)?`/`(...| ...)` groups, so a rule whose final
  top-level alternative happens to end with a parenthesized optional group right
  before `;` can still be a false read — always eyeball the actual rule body named
  in the error before editing.
- Aggregator detection is based on `<packaging>pom</packaging>` in the directory's
  own `pom.xml`; a directory with no `pom.xml` at all is never treated as an
  aggregator.
- The `<module>` order check is plain case-insensitive string sort, not natural/
  numeric sort, so a list like `java8, java9, java20, java27` (the repo's actual,
  intentional order) is flagged even though it reads correctly to a human — the
  check only reports the first out-of-order pair it finds, so always eyeball the
  surrounding list rather than blindly applying `sorted()`.
