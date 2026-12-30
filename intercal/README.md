# INTERCAL Grammar

[INTERCAL](https://en.wikipedia.org/wiki/INTERCAL) ("Compiler Language
With No Pronounceable Acronym") is an esoteric programming language created
in 1972 by Don Woods and James Lyon as a parody of contemporary programming
languages. Its hallmarks include mandatory politeness (`PLEASE`), the
`COME FROM` control-flow statement, variable "mingle" (`$`) and "select"
(`~`) operators, and statement-level execution probability (`%`).

This grammar targets **C-INTERCAL**, Eric S. Raymond and Louis Howell's
widely-used reimplementation of the original 1972 INTERCAL-72 language
(itself documented in Woods & Lyon's reference manual). C-INTERCAL is a
superset of INTERCAL-72: it keeps the original statement set and syntax but
adds computed `COME FROM` (`COME FROM <expression>`, jumping to the
`COME FROM` statement whose label matches the current value of the
expression, rather than only a fixed label) and relaxes the original
requirement that numeric constants be spelled out as English number-words
(e.g. `#ONE`), instead accepting plain decimal numerals (`#1`) as most
modern INTERCAL implementations and example programs do.

## Source

[The C-INTERCAL project](http://www.muppetlabs.com/~breadbox/intercal/)
(resources and implementations for INTERCAL and C-INTERCAL)

## Specification

[The INTERCAL Programming Language Revised Reference Manual](http://www.muppetlabs.com/~breadbox/intercal-man/)
— the original Woods & Lyon INTERCAL-72 reference manual as revised for
C-INTERCAL by Louis Howell and Eric S. Raymond. See also the
[esolangs.org INTERCAL article](https://esolangs.org/wiki/INTERCAL) and the
[Wikipedia INTERCAL article](https://en.wikipedia.org/wiki/INTERCAL) for a
higher-level overview and links to further dialect documentation
(CLC-INTERCAL, INTERCAL64, etc.), which this grammar does not target.

## Notes

This grammar covers the core, "classic" INTERCAL-72 / C-INTERCAL statement
set exercised by the example programs: `PLEASE`/`DO` statement prefixes
(mandatory politeness), parenthesized line labels (`(1000)`), assignment
(`<-`) to spot (`.1`), twospot (`:1`), tail (`,1`), and hybrid (`;1`)
variables, the mingle (`$`) and select (`~`) binary operators, `READ OUT`
and `WRITE IN`, subroutine-style `NEXT`/`RESUME`, `FORGET`, `ABSTAIN
FROM`/`REINSTATE` (by either a gerund such as `READING OUT` or a target
label), fixed and computed `COME FROM`, `GIVE UP`, and trailing `%n`
statement-probability suffixes.

Scope limitations:

* Only a representative subset of INTERCAL-72's statement gerunds is
  defined (enough to exercise `ABSTAIN`/`REINSTATE`); the full gerund list
  in the reference manual is larger.
* The unary logical operators are limited to `NOT`; the original's bitwise
  "interleave" unary operators (over/under, implemented with special
  Unicode-adjacent glyphs in some renderings of the manual) and the spot's
  select/mingle precedence rules from the reference manual's formal syntax
  are simplified to a single left-to-right binary-operator chain.
* `ABSTAIN`/`COME FROM` targets, and the `%` probability's statistical
  effect, are purely syntactic here — this grammar performs no semantic
  analysis, interpretation, or program execution, only parsing.
* As noted above, numeric constants are parsed as plain decimal numerals
  (the C-INTERCAL convention), not as the original INTERCAL-72 English
  number-words.

Entry rule: `program`
