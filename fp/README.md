# FP Grammar

[FP](https://en.wikipedia.org/wiki/FP_(programming_language)) is the
point-free, combinator-based functional language John Backus defined in his
1977 ACM Turing Award lecture, published as "Can Programming Be Liberated
from the von Neumann Style? A Functional Style and Its Algebra of Programs"
(Communications of the ACM, 21(8), August 1978). FP programs are not built
from variables and recursive equations in the usual style; instead, a
program is a function built by combining a small set of *primitive
functions* with a small, fixed set of *functional forms* (composition,
construction, condition, apply-to-all, insert, and constant), and applying
the result to an *object* (an atom or a sequence of objects).

## Source

John Backus's paper is the language's origin; there is no separate
implementing organization. See the Specification section below for a copy
of the paper itself.

## Specification

* [Backus, "Can Programming Be Liberated from the von Neumann Style?"](https://www.dcs.gla.ac.uk/~wpc/grcs/backus.pdf)
  (CACM 21(8), August 1978) — this is the link used above and the copy
  saved locally at [`docs/backus-1978-cacm.pdf`](docs/backus-1978-cacm.pdf).
  Both the live link and the local copy were fetched and confirmed to
  resolve while writing this grammar.
* A second scanned copy is also available from the Software Preservation
  Group's archive, [Backus-Von_Neumann_Style-RJ2234-1978.pdf](https://softwarepreservation.computerhistory.org/FP/doc/Backus-Von_Neumann_Style-RJ2234-1978.pdf),
  for cross-reference, though the `docs/` copy saved in this directory is
  the `dcs.gla.ac.uk` text.

Section 5 ("An Algebra of Programs...") and the Appendix ("A Summary of FP")
of the paper lay out the primitive functions, functional forms, and object
syntax this grammar implements.

## ASCII notation

Backus's paper uses a handful of mathematical symbols that are awkward to
type and lex reliably in a plain ASCII `.g4` grammar (a small superscript
circle for composition, a Greek alpha and an "alpha-hook" for apply-to-all
and apply-insert, a long right-arrow for the conditional, etc). This grammar
therefore uses the ASCII transliterations below, which are both documented
here and enforced by `FP.g4`'s lexer rules. This is a deliberate adaptation
for this grammar, not an attempt to reproduce Backus's typeset notation
character-for-character.

| Backus's notation            | This grammar          | Meaning                                              |
|-------------------------------|------------------------|-------------------------------------------------------|
| `f o g` (small circle)         | `f o g`                | composition: apply `g`, then `f`                      |
| `f:x`                          | `f:x`                  | application: apply function `f` to object `x`          |
| `[f1, ..., fn]`                 | `[f1, ..., fn]`         | construction: `[f1,...,fn]:x = <f1:x,...,fn:x>`        |
| `p -> f; g`                    | `p -> f; g`            | condition: if `p:x` then `f:x` else `g:x`               |
| α*f* (apply-to-all)            | `alpha f`              | apply `f` to every element of a sequence                |
| `/f` (insert, a.k.a. reduce)   | `/f`                   | insert `f` between every pair of elements of a sequence |
| `~x` (constant)                | `~x`                   | the function that always returns object `x`             |
| `<x1, x2, ..., xn>`             | `<x1, x2, ..., xn>`     | a sequence object; `<>` is the empty sequence            |
| `def name = f`                 | `def name = f;`        | name a function (this grammar requires a terminating `;`)|

Additional, grammar-specific choices made for a workable ANTLR4 lexer/parser:

* **Statement terminators.** Backus's own notation does not require a
  trailing symbol after a `def` or after a bare function application; this
  grammar requires every top-level `def ... = ...` and every top-level
  `f : x` application to end with `;`, purely so the parser can tell where
  one top-level construct ends and the next begins.
* **Arithmetic and other primitives are named, not symbolic.** Backus's
  summary table includes primitives written with bare operator symbols
  (e.g. `+`, `-`, `*`, `%` for the four arithmetic primitives). To keep the
  lexer simple and avoid clashing with this grammar's own operator symbols
  (`:`, `~`, `/`, `->`), this grammar spells these out as ordinary
  identifiers instead — e.g. `add`, `sub`, `mul`, `div` — exactly like the
  other named primitives (`hd`, `tl`, `id`, `trans`, `eq0`, `lt0`, `neg`,
  `last`, `sub1`, ...). Any such identifier is accepted by the grammar as a
  function name; this grammar does not hard-code the specific list of
  "real" FP primitives; which identifiers are actually meaningful is a
  matter for an interpreter built on top of this parser, not the grammar.
* **Atoms vs. sequences.** An `object` is either an `atom` (a number,
  double-quoted string, `T`/`F` boolean, or bare identifier used as a
  symbolic atom) or a `sequence` (`<...>`, comma-separated, which may
  nest and may be empty).
* **Reserved words.** `def`, `alpha`, `T`, and `F`, and the single-letter
  infix token `o`, are reserved and cannot be used as ordinary function or
  atom identifiers in this grammar, since they are lexed as fixed keywords.

## Notes

* Comments run from `--` to end of line (not part of Backus's original
  notation — FP programs in the paper are typeset, with prose
  interspersed — but a lexer convention is necessary for runnable example
  files; `--` was chosen since it does not collide with any operator
  this grammar uses).
* `condExpr` is right-recursive (`p -> f ; condExpr`), so chains like
  `p1 -> f1 ; p2 -> f2 ; g` parse as nested conditions, matching how
  Backus chains conditionals in the paper's examples.
* This grammar does not model Backus's separate "functional forms algebra"
  equivalences (e.g. the algebraic identities in Section 6 of the paper
  used to transform programs) — it only parses FP's concrete surface
  syntax, which is the scope of a grammars-v4 grammar.
* Example `12_factorial.fp` in `examples/` writes a self-referential `def`
  (`fact` appearing in its own body) purely to exercise the grammar's
  condition/composition/construction forms together, as in Backus's own
  factorial example in the paper — this grammar has no opinion on whether
  a name may recursively refer to itself; that is a semantic concern for
  an interpreter, not a parsing concern.

Entry rule: `program`
