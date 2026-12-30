# Mercury Grammar

[Mercury](https://mercurylang.org/) is a purely declarative logic/functional
programming language created in 1995. Its clause and term syntax is a direct
descendant of Prolog, but it adds Haskell-style static typing, mode
declarations (which describe how a predicate's arguments are used: input,
output, or destructively updated), and determinism declarations (which
describe how many solutions a predicate/function can have), all checked at
compile time.

## Source

[The Mercury project](https://mercurylang.org/)

## Specification

[The Mercury Language Reference Manual](https://mercurylang.org/information/doc-latest/mercury_reference_manual/index.html)
([PDF](https://mercurylang.org/information/doc-latest/mercury_reference_manual.pdf))

See also the [documentation index](https://mercurylang.org/documentation/documentation.html)
for the companion library manual, user's guide, and transition guide.

## Notes

This grammar is deliberately scoped differently from the sibling
[`prolog`](../prolog) grammar in this repository. `prolog/prolog.g4` models
Prolog's generic `term`/`clause` syntax (ISO Prolog `p_text` of directives and
clauses built from an open-ended operator table) and has no notion of modules,
types, or modes — those concepts don't exist in standard Prolog. Mercury
reuses Prolog-style terms and clauses for predicate/function *bodies* and
*goals*, but wraps them in a distinct module system and declaration layer that
Prolog has no equivalent of:

* `:- module Name.` / `:- interface.` / `:- implementation.` / `:- end_module
  Name.` structure every Mercury source file into a public interface section
  and a private implementation section.
* `:- type` declarations define discriminated unions (`--->`), type
  equivalences (`==`), or abstract (interface-only) types.
* `:- pred` / `:- func` declarations give a predicate or function's argument
  and (for functions) result types, which may be mode-qualified inline with
  `::`.
* `:- mode` declarations describe argument directions (`in`, `out`, `di`,
  `uo`, and instantiation-qualified modes such as `in(SomeInst)`) and a
  `:- inst` declaration can bind a name to a custom instantiation state.
* Every `:- pred`/`:- func` is also given a determinism (`det`, `semidet`,
  `nondet`, `multi`, `cc_nondet`, `cc_multi`, `failure`, `erroneous`),
  something Prolog has no counterpart for at all.
* Goals add an explicit `( if G1 then G2 else G3 )` form (distinct from
  Prolog's `->`/`;` combination), plus `not`, and `some`/`all` quantifiers
  over explicit variable lists.

This grammar implements that module/type/mode/determinism layer, plus a
Prolog-like goal and term grammar (compound terms, lists with `[H | T]`
syntax, arithmetic/comparison/unification operators, double-quoted strings,
`%` line comments and `/* ... */` block comments, and Mercury's `!X`/`!.X`/
`!:X` state-variable notation) sufficient to parse ordinary Mercury source
modules. It does not attempt full operator-precedence parsing of Mercury's
user-definable operator table, nor every `pragma`/foreign-language-interface
form described in the reference manual's "Foreign language interface"
chapter — those are out of scope for parsing ordinary Mercury programs and
are left as a known limitation, the same way `prolog/prolog.g4` leaves
operator-table extension unimplemented (see its `operator_` rule TODOs).

Entry rule: `program`
