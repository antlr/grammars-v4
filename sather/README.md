# Sather Grammar

[Sather](https://en.wikipedia.org/wiki/Sather) is an object-oriented
programming language that originated around 1990 at the International
Computer Science Institute (ICSI) at the University of California,
Berkeley, developed by an international team led by Steve Omohundro. It
is derived from Eiffel, and adds features such as multiple inheritance
(via `include` clauses and multiple declared supertypes), parameterized
("generic") classes, iterators as first-class control-flow abstractions,
and functional/closure-style programming, while deliberately simplifying
or dropping some Eiffel features for efficiency and clarity.

## Source

[GNU Sather project](https://ftp.gwdg.de/pub/gnu/www/software/sather/) —
a mirror of the GNU Sather distribution (the original ICSI project site
and gnu.org mirrors of it are no longer reliably reachable; this GWDG FTP
mirror of the GNU software archive hosts the same documentation tree).
See also [the ICSI Sather history page](https://ftp.gwdg.de/pub/gnu/www/software/sather/ICSI_Sather/history.html)
for background on the ICSI and GNU Sather implementations.

## Specification

[Sather - Language Specification](https://ftp.gwdg.de/pub/gnu/www/software/sather/Doc/specification.html/index.html)
(HTML edition of the Sather 1.1 language specification by David
Stoutamire and Stephen Omohundro, edited by Norbert Nemec) — the
authoritative reference for class/feature syntax, control flow,
iterators, and the Sather 1.1 extensions.

## Notes

The original ICSI technical report (TR-96-012, "The Sather 1.1
Specification") and the `gnu.org` copies of the same documentation could
not be reached while writing this grammar (connection refused from this
environment), so the GWDG FTP mirror of the GNU Sather documentation
tree linked above was used instead to check the grammar against the
language's actual syntax; it mirrors the same specification content.

This grammar covers Sather's core declarative and imperative surface:
class headers (`abstract`/`value`/`partial`, parameterized with `{T}`,
and with zero or more supertypes after `<`), `include` clauses for
mixing in further supertypes inside a class body, `attr`/`const`/`shared`
feature declarations, routine (method) declarations with parameters,
return types, and `pre`/`post` condition expressions, local variable
declarations, `if`/`elsif`/`else`, `loop`, `return`, `yield`, assignment,
and a standard expression grammar (arithmetic, relational, and boolean
operators, feature calls, array-style indexing, `new`, `self`, and
literals). Iterator features and iterator *calls* (e.g. `1.upto!(10)`,
`while!(...)`, `break!`) are handled by allowing an identifier to end in
`!`, rather than as a separate lexical/syntactic category, since in
Sather the `!` is simply part of the iterator feature's name at both its
definition and call sites. The bound-iterator type abstraction `ITER{T}`
(used to type a routine parameter that accepts an arbitrary iterator) is
supported as a type. Not implemented: Sather's full numeric literal
syntax (radix/based literals), `dead`/other rarely-used statement forms,
and the Sather 1.1 concurrency/distribution extensions (`par`, clustering
annotations, etc.), none of which are exercised by the example programs.

Entry rule: `program`
