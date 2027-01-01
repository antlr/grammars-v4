# Euphoria Grammar

[Euphoria](https://en.wikipedia.org/wiki/Euphoria_(programming_language)) is a
simple, dynamically-typed, interpreted (and optionally translated/compiled)
programming language first released in 1993 by Rapid Deployment Software
(RDS). It was designed for ease of learning and rapid application
development, with a small core of C-like but keyword-heavy control
structures, a built-in flexible "sequence" data type (dynamic, nestable
arrays), and no `#`-style preprocessor or comment syntax — line comments use
a leading `--` instead.

## Source

[OpenEuphoria](https://openeuphoria.org/) is the open-source successor
project that maintains the language and its toolchain today, after RDS's
original closed-source releases.

## Specification

[OpenEuphoria Language Reference](https://openeuphoria.org/docs/langref_index.html)
(part of the full [OpenEuphoria manual](https://openeuphoria.org/docs/)).

## Notes

This grammar targets the **classic Euphoria 3.x dialect** (which is also
compatible with the earlier, closed-source 2.x releases from RDS), not the
later OpenEuphoria 4.x dialect. The two share the same core procedural
syntax covered here — `sequence`/`integer`/`atom`/`object` type keywords for
variable declarations, `constant`, `procedure ... end procedure`,
`function ... end function` with `return`, `if`/`elsif`/`else`/`end if`,
`while ... end while`, `for ... end for` (with optional `by` step), `exit`,
sequence literals (`{1, 2, 3}`) with indexing (`s[1]`) and slicing
(`s[2..4]`), the `include` statement, and `--` line comments — which is why
the OpenEuphoria manual linked above (itself a direct, mostly-unchanged
descendant of RDS's original 3.x reference) is used as the specification.
4.x-only additions are deliberately **not** covered by this grammar,
including: namespaces and qualified `include ... as name`, `switch`/`case`,
block comments (`/* ... */`), object-oriented `public`/`export`/`override`
routine qualifiers, and the `routine_id`/first-class-routine syntax changes
introduced after the 3.x line. The original Rapid Deployment Software site,
rapideuphoria.com, which hosted the canonical 3.x-era manual, is still
reachable sometimes but responded unreliably while this grammar was being
written, so the stable, currently-maintained OpenEuphoria copy is linked
instead.

Scope limitations: user-defined `type` declarations, multiple-assignment/
sequence-destructuring targets (e.g. `{x, y} = {1, 2}`), and the handful of
built-in routines (`puts`, `length`, `printf`, etc.) are not special-cased
by the grammar — calls to them parse through the ordinary function-call
rule, since Euphoria has no separate syntax for built-ins versus
user-defined routines.

Entry rule: `program`
