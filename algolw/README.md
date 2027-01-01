# ALGOL W Grammar

[ALGOL W](https://en.wikipedia.org/wiki/ALGOL_W) is a 1966 programming
language designed by Niklaus Wirth and C.A.R. Hoare at Stanford University
as a proposed (but ultimately not adopted) successor to ALGOL 60. It is a
block-structured, ALGOL-family procedural language that notably introduced
records and references to the ALGOL family, which directly influenced
Wirth's subsequent design of Pascal.

## Source

[algol60.org](https://www.algol60.org/), a site maintaining historical
ALGOL documentation.

## Specification

[ALGOL W Language Description](https://www.algol60.org/docsW/algolw.pdf),
by Henry Bauer, Sheldon Becker, Susan L. Graham, Edwin Satterthwaite and
Richard L. Sites, Stanford University / IBM, June 1972. This is the
official reference manual the grammar was built and checked against,
including its formal `<nonterminal> ::= ...` syntax appendix embedded
throughout the body text (there is no single consolidated BNF appendix;
each section's "Syntax" subsection gives the productions for that
construct).

A local copy is saved at
[`docs/algolw-language-description-1972.pdf`](docs/algolw-language-description-1972.pdf),
per this repository's convention of keeping an authoritative copy of
sourced specs alongside the grammar, since links to documents of this
vintage are prone to rotting.

## Notes

- The manual parameterizes most of its expression and statement rules by a
  metasyntactic symbol `T`, ranging over the simple types (`integer`,
  `real`, `long real`, `complex`, `long complex`, `logical`, `bits`,
  `string`, `reference`), which produces a family of syntactically
  identical, per-type nonterminals (e.g. `<integer expression>`,
  `<real expression>`). Since ANTLR has no static type system and this is
  a parser grammar rather than a type checker, every such `<T foo>` family
  is collapsed into a single untyped `foo` rule, the same simplification
  this repository's `algol60` grammar makes for ALGOL 60's own
  type-parameterized rules.
- Likewise, the manual's own syntax makes `<variable>` (simple variable,
  array designator, field designator), `<function designator>`, `<record
  designator>`, and part of `<substring designator>` all reduce, for an
  identifier followed by zero or more parenthesized tails, to the same
  surface syntax `identifier ( args ) ( args ) ...` — the manual resolves
  the choice between these readings semantically (by what kind of
  quantity the identifier denotes), not syntactically. This grammar keeps
  that ambiguity merged into a single `designator` rule, exactly as the
  reference language itself does.
- The manual's "not" symbol is the EBCDIC character `¬`, uncommon on
  modern keyboards and in modern source encodings. The grammar accepts the
  literal `¬` as well as the ASCII `~` substitute used by some surviving
  ALGOL W reimplementations, for both `¬` (not) and `¬=` / `~=`
  (not-equal).
- The "identifier immediately following `end` is a comment" rule (manual
  section 1.2) is implemented structurally: every block/case/procedure
  terminator is a `blockEnd` rule of `End_ Identifier?`, rather than being
  swallowed by the lexer.
- Scope is the full language described in the manual: all simple types,
  arrays, record classes and references, procedure and function
  declarations (including `value`/`result`/`value result`/array/procedure
  formal parameters and `fortran`/`algol` external references), the full
  expression precedence hierarchy, and all statement forms (blocks,
  assignment, procedure calls, `goto`, `if`/`else`, `assert`, `case`,
  `for`/`while`, and the standard I/O procedures `READ`, `READON`,
  `READCARD`, `WRITE`, `WRITEON`, `IOCONTROL`).
- Example inputs under `examples/` were written for this grammar based on
  the syntax and worked examples given throughout the manual (Sections 3
  through 7); they are not drawn from a separate corpus of historical
  ALGOL W programs.

Entry rule: `program`
