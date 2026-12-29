# OCaml Grammar

[OCaml](https://ocaml.org/) is a statically-typed, strict (eager) functional
programming language with type inference, an ML-style module system,
pattern matching, and an object layer. It is maintained by Inria and widely
used for compilers, static analysis tools, and other language tooling.

## Source

https://ocaml.org/

## Specification

https://ocaml.org/manual/latest/

## Notes

This grammar covers a practical core of OCaml: `let` / `let rec` bindings,
anonymous functions (`fun`, `function`), `match`/`try`/`with`, `if`/`then`/
`else`, lists, tuples, records, variant (algebraic) and record type
definitions, modules (`module`/`struct`/`end`), module types
(`module type`/`sig`/`end`), functors, `open`, and exceptions.

It does not implement the full OCaml language: object-oriented classes,
polymorphic variants, GADTs, labeled/optional arguments, local module `let
open` syntax, PPX attributes/extension points, and the full operator-section
and custom-operator-fixity machinery are deliberately out of scope. Operator
precedence/associativity is not strictly enforced by this grammar (similar to
this repository's `standardml` grammar) — some expressions may admit more than
one parse; consumers needing exact OCaml precedence should post-process or
otherwise constrain the parse.

Entry rule: `main`
