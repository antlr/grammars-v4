# Interlisp Grammar

[Interlisp](https://en.wikipedia.org/wiki/Interlisp) is an early Lisp dialect
and programming environment, developed from 1966-67 at BBN and later at
Xerox PARC (as Interlisp-D, running on the D-machine workstations). It was
influential for its sophisticated environment tooling — the structure
editor (SEdit), the "Do What I Mean" (DWIM) error-correction facility, and
Masterscope — as much as for its core language. This grammar covers only
the **core s-expression reader syntax** of the language, not the
environment/editor tooling.

## Source

[Interlisp.org](https://interlisp.org/) — the modern home of the Interlisp
project, hosting the Medley Interlisp environment (the continuation of
Interlisp-D) and its documentation.

## Specification

[Medley Reference Manual, Volume I: Language](https://interlisp.org/documentation/IRM.pdf)
(Venue, April 1993; copyright 1985, 1991, 1993) — this is the direct
descendant of Warren Teitelman's *Interlisp Reference Manual*: the same
document lineage, kept up to date as the "Interlisp-D Reference Manual" and
then the "Medley Reference Manual" as the Xerox PARC environment was
carried forward. It is hosted directly by, and linked from,
[interlisp.org](https://interlisp.org/) itself. A copy is also saved
locally at
[`docs/Medley-Language-Reference-Manual.pdf`](docs/Medley-Language-Reference-Manual.pdf).

Older editions closer to the original 1974/1978 Xerox PARC printings are
also archived at
[softwarepreservation.org](https://www.softwarepreservation.org/projects/LISP/interlisp/Interlisp-Oct_1978.pdf),
but were not the source used to build this grammar (that PDF is a large,
likely-scanned file; the interlisp.org copy above has a clean, directly
extractable text layer and was confirmed to cover the same reader syntax).

## Notes

This grammar was built and checked against Chapters 2 ("Litatoms"), 4
("Strings"), 7 ("Numbers and Arithmetic Functions"), 9 ("Lists"), and 10
("Function Definition, Manipulation and Evaluation") of the Medley Reference
Manual linked above (extracted with `pdftotext -layout`, which produced
clean text directly — no OCR was needed). What was verified there, and is
reflected in the grammar, differs from generic/Common-Lisp assumptions in a
few specific ways:

* **Strings use `%` as the escape character, not `\`.** Per Chapter 4: "A
  string is typed as a double quote ("), followed by a sequence of any
  characters except double quote and %, terminated by a double quote. To
  include % or " in a string, type % in front of them." This grammar's
  `STRING` rule reflects that exactly.
* **The single-escape character for symbols is also `%`** (used to embed an
  otherwise-special character, such as a parenthesis, inside a litatom);
  `|...|` is the multiple-escape character, as in Common Lisp. Both are
  documented in the manual's SEdit chapter (16), which explicitly contrasts
  Interlisp's `%` with Common Lisp's `\` for this purpose.
* **A floating-point number requires a `.` or an `E` exponent marker.** Per
  Chapter 7: a bare run of digits is always an integer, and the exponent
  marker is `E` only — the manual explicitly calls out `1000D`, `1000F`,
  and `1E3D` as "perfectly legal literal atoms" (i.e. ordinary symbols),
  *not* numbers, since `D`/`F` are not valid Interlisp exponent letters.
  This grammar's lexer reproduces that: a token with a trailing
  non-numeric/non-`E` letter falls through to `SYMBOL` rather than `NUMBER`.
* **`DEFINEQ` is the normal way functions are defined**, taking any number
  of `(NAME DEFINITION)` forms, where `DEFINITION` is either an explicit
  `(LAMBDA ...)`/`(NLAMBDA ...)` or the shorthand `(ARGS . BODY)` (Chapter
  10). This grammar does not special-case `DEFINEQ`, `LAMBDA`, `NLAMBDA`,
  or `COND` as distinct syntax — like the repository's existing
  `common-lisp/` grammar, they are ordinary lists headed by a symbol, which
  is how the Interlisp reader itself treats them (the reader has no
  knowledge of function-defining forms; only `EVAL`/`DEFINEQ` do).
* **The `'` read-macro is confirmed** to convert `'FOO` into `(QUOTE FOO)`
  (noted in Chapter 19 of the manual), matching the Common Lisp convention
  and this grammar's `common-lisp/` sibling.
* **Comments**: the manual's primary comment facility (Chapter 25,
  "Comment Feature") is `(* ...)`, an ordinary list headed by the symbol
  `*`, used by `PRETTYPRINT`; it is not special reader syntax; no grammar
  rule is needed for it; it already parses as an ordinary `list`. The
  manual separately documents `;`-to-end-of-line as a comment convention
  recognized by the SEdit structure editor and settable via `COMMENTFLG`
  (Chapter 16); this grammar implements `;`-to-end-of-line as a skipped
  lexer token, matching the examples in `examples/`, since the examples here
  are plain text files read with the ordinary reader, not SEdit sessions.
* **Numbers** (Chapter 7): small integers, large integers, bignums, and
  floating-point numbers all read with the same surface syntax as an
  optionally-signed digit sequence, optionally followed by a decimal point
  and/or an `E`-exponent; this grammar does not distinguish the numeric
  *subtypes* (that's a runtime/representation distinction in Interlisp, not
  a reader-syntax one) and maps them all to one `NUMBER` token.

What was **not** verified from the manual, and is therefore out of scope
for this grammar: the "CLISP" facility (Chapter 21 of the manual), an
English-like syntax extension layered on top of the base reader that lets
users type near-English iterative statements; it is a distinct, separately
compiled sublanguage translated into ordinary Interlisp forms, not part of
the base reader grammar, and is left for a possible future, separate
grammar. Likewise out of scope: the structure-editor-level (SEdit)
representation of code, which is a tree the editor manipulates directly
rather than text read by `READ`.

Entry rule: `file_`
