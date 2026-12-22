# Hare Grammar

[Hare](https://harelang.org/) is a systems programming language designed to
be simple, stable, and robust. It uses a static type system, manual memory
management, and a minimal runtime, and is aimed at operating systems, system
tools, compilers, networking software, and other low-level, high-performance
work.

## Source

https://harelang.org/

## Specification

https://harelang.org/specification/ (the draft specification; the actual
document is served as a PDF at https://harelang.org/specification.pdf). This
grammar is a direct transcription of that specification's own formal
grammar, given in full in its "Appendix A: Language syntax summary", cross-
checked against the surrounding body text wherever the appendix's PDF-to-
text extraction was ambiguous (e.g. where a line break obscured whether a
`|` was the EBNF's own alternation marker or a literal Hare `|` token).

## Notes

This is one of the few grammars in this repo built from a specification that
gives a complete, formal EBNF grammar rather than prose -- most of this
grammar is therefore a close transcription, not a reconstruction. The few
deliberate departures from the appendix's literal text are:

- **Left recursion removed.** The specification's `postfix-expression` and
  `cast-expression` productions are left-recursive (each suffix form, such
  as a field access or a call, is defined as "`postfix-expression` followed
  by ..."). This grammar instead uses the standard base-plus-suffixes
  rewrite (`postfixExpression: postfixBase postfixSuffix*`) and an iterative
  suffix chain for casts, which accept exactly the same language without
  left recursion -- a standard, non-semantic transformation.
- **Right-recursive comma/pipe lists rewritten iteratively.** The
  specification writes lists like `struct-union-fields` or `tagged-types`
  as right recursion (`X | X , rest`); this grammar uses the equivalent
  `X (',' X)* ','?` form throughout, for the same reason.
- **`name` used in place of a bare `identifier` in a few expression/type
  positions.** The specification's own grammar says `plain-expression` is
  just a bare `identifier`, and likewise for `alias-type` and one branch of
  `struct-literal` -- but real Hare code routinely references a module-
  qualified path in exactly these spots (`fmt::println(...)`, a type like
  `io::error`, a literal like `io::file { ... }`). This was not a guess: it
  was confirmed necessary by testing this grammar against Hare's own
  homepage example, which fails to parse under the literal appendix text.
  This grammar therefore uses `name` (identifier, optionally `::`-qualified)
  at those three spots instead.
- **A handful of operand productions widened.** `offset-expression`,
  `object-selector`, `insert-operand`, and `delete-operand` are each
  restricted by the specification to a narrow syntactic subset of
  `postfix-expression` (e.g. only a field access, or only something
  parenthesized) for *static*-semantic reasons -- roughly, "this must be
  addressable." A context-free surface grammar can't usefully enforce that
  restriction anyway, so this grammar accepts the full `postfixExpression`
  production at each of those points instead.
- **Attributes given individual tokens.** The specification's lexical
  grammar groups `@fini`, `@init`, `@packed`, `@symbol`, `@test`,
  `@threadlocal`, and `@undefined` as one token class ("attribute: one of
  ..."), but each is only valid in a different, specific grammar position.
  This grammar gives each one its own lexer token instead, so the parser
  can route them correctly -- this changes nothing about what is accepted,
  only how the lexer's token types are organized.
- **`annotation` (`#[...]`) given a placement.** The specification defines
  `annotation` (`#[identifier annotation-tokens?]`, where `annotation-tokens`
  is "a balanced list of tokens") in its lexical grammar, but never
  references it from any other production in the appendix -- so where an
  annotation may actually appear is not specified. This grammar permits zero
  or more annotations before a declaration, a reasonable but not spec-
  mandated placement, and models `annotation-tokens` as a parser-level
  balanced-token-tree (since a truly balanced construct isn't a regular
  language and so can't be a single lexer token).

Everything else below the specification's "Expressions", "Types",
"Declarations", and "Units" appendix headings was transcribed directly,
including the full, explicit binary-operator precedence chain (logical-or
loosest, down through logical-xor, logical-and, equality, comparison,
inclusive-or, exclusive-or, and, shift, additive, multiplicative, to cast
and unary), which the specification states outright rather than leaving
implicit.

Entry rule: `subUnit`.

## Examples

The `examples/` directory contains 10 Hare programs: the language's own
homepage example (`use`, `for`-each over an array literal, module-qualified
calls); structs, a tagged-union type, an enum, a nullable pointer alias, and
`match`/`switch` over them; error types, tuple types, a variadic function,
`@init`/`@test` attributes, builtin expressions (`alloc`/`free`/`assert`/
`size`/`align`/`len`), and `as`/`is` casts; tuple-binding destructuring
(`let (a, b) = (1, 2)`); a labeled `for` loop with a labeled `break`;
a `@packed` struct type declared separately from, and then constructed via,
its named-literal form; the three `use` import forms (plain, aliased, and
`::{...}`/`::*`); slicing expressions and slice-mutation (`append`/
`insert`/`delete`) in both their plain and `static` forms; pointer types,
dereference and address-of, and the `offset`/`size`/`align` builtins; and
function types used as parameters (passed by `&function`), a parameter with
a default value, and a variadic parameter.
