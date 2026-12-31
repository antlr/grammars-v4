# SPEAKEASY-2 Grammar

[SPEAKEASY](https://en.wikipedia.org/wiki/Speakeasy_(computational_environment))
is an interactive, array/matrix-oriented numerical and scientific computing
language developed at Argonne National Laboratory starting in the late
1960s, aimed at scientists and engineers rather than professional
programmers. It supports an interactive "manual mode" (statements are typed
and executed directly, with results auto-printed) and a "program mode"
(a named, numbered/labeled sequence of statements is defined once with
`PROGRAM name ... END` and invoked repeatedly with `EXECUTE name`).
"Speakeasy-2" is an evolutionary stage of the language identified in HOPL's
language-lineage listing, distinct from the later, separately-named
"Speakeasy-3" (1976).

## Source

[Argonne National Laboratory](https://en.wikipedia.org/wiki/Argonne_National_Laboratory),
which developed SPEAKEASY and operated it as a computing service for
scientific users. (The lab's own `anl.gov` site returns HTTP 403 to
automated fetches, so the Wikipedia article is linked here instead as a
link that reliably resolves.)

## Specification

Cohen, S., Fink, J., Serduke, F.J.D., and Kriloff, H.Z., "A Guide to TSO
Speakeasy," ANL-75-44, Argonne National Laboratory (1975):
<https://www.osti.gov/servlets/purl/5051988>

A local copy is saved at `docs/anl-75-44-tso-speakeasy.pdf` per this
repository's convention of keeping PDF/HTML specs for grammars built from
them.

## Notes

This grammar was built and checked against the 1975 "A Guide to TSO
Speakeasy" manual (ANL-75-44), a 75-page tutorial covering both manual mode
and program mode. Importantly, that document is titled simply "A Guide to
TSO Speakeasy" and does **not** anywhere call itself "Speakeasy-2" by that
exact name. HOPL's language-history page lists "Speakeasy 2" as a named
evolutionary stage of the language, distinct from the later "Speakeasy-3"
(1976), and this 1975 TSO guide is from the right era and lineage to
plausibly represent that "Speakeasy-2" generation — but that exact
version-label match is not independently confirmed. This grammar is named
`speakeasy2` to match this repository's gap-list entry for "Speakeasy-2",
on the basis that this manual is the best-documented source available from
the right era/lineage, not on a confirmed name match.

Scope and modeling notes:

- Both operating modes are modeled as a single flat sequence of
  interactive-style lines (`session : eol* line* EOF`). A `PROGRAM name`
  line and its terminating `END` line are themselves just two more
  statements in that sequence, rather than a single nested block rule; the
  statements in between (including `FOR`/`ENDLOOP`, `GO TO`, labels,
  `RETURN`, `CONTINUE`) are plain top-level statements too. This mirrors
  how the manual actually shows a program being typed in line-by-line, and
  keeps the grammar simple, at the cost of not structurally enforcing that
  a `GO TO`/label/`FOR`/`ENDLOOP`/`RETURN`/`CONTINUE` only appears inside a
  `PROGRAM ... END` block.
- `.AND.` and `.LE.` are confirmed directly from the extracted manual text
  (the `WHERE` example using both). `.OR.` is not shown explicitly in the
  extracted text but is included as the natural logical counterpart to
  `.AND.`; this is a documented inferred addition, not independently
  verified against the manual.
- The manual mentions that multiple statements can appear on one physical
  line, and an example explicitly uses `;` as the separator ("Note the use
  of a semicolon to separate two statements entered on the same line."), so
  `;` is used as the statement separator here.
- `TABULATE` is modeled as its own command-style statement
  (`TABULATE expr, expr, ...`, no parentheses), distinct from ordinary
  function-call syntax (`NAME(args, ...)`), matching how it appears in the
  manual's example (`TABULATE X, F, II`).
- Labels (`label:`) are only recognized directly before a statement, as
  shown in the manual's examples (`A:`, `P:`); label scoping/validity is
  not enforced structurally beyond that.
- Line numbers (as in `2 Y=X**2-4`) are accepted as an optional leading
  token on any line but are not semantically significant to the grammar
  (no renumbering/collision checks).

Entry rule: `session`
