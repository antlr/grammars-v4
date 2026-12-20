# Rattle Grammar

[Rattle](https://github.com/anthropics/rattle) is a research-preview,
Rust-like programming language published by Anthropic, built around proving
code correct rather than just running it. A Rattle crate is layered on top
of Rust's own syntax, type system, and standard library, and adds a second,
non-executing layer: function signatures can carry `requires`/`ensures`
contract clauses, and structs/impls can carry `ghost` members, all stated as
propositions in a separate proof language (AnTT) that the prover checks and
that never runs. The repository also ships AnTT itself and a formal x86/Linux
model, used together to verify things like a `zlib` reimplementation and a
ray tracer, and to boot Linux inside the model.

Note: this is unrelated to the identically-named esoteric single-character-
command language also called "Rattle" (https://esolangs.org/wiki/Rattle);
that one lives in a separate grammar directory in this repo if present.

## Source

https://github.com/anthropics/rattle

## Specification

https://github.com/anthropics/rattle/blob/main/rattle/docs/GUIDE.md -- the
Rattle language guide, which describes the surface syntax (including the
contract-clause and ghost-member extensions over Rust) and the semantics of
each contract attribute. The root https://github.com/anthropics/rattle/blob/main/README.md
and the sub-crate https://github.com/anthropics/rattle/blob/main/rattle/README.md
were also read directly while building this grammar.

## Notes

**This grammar is a layer on top of this repo's existing `rust/` grammar.**
The `rattle/` directory mirrors `rust/`'s file layout exactly (`RattleLexer.g4`/
`RattleParser.g4`, plus a per-target `RattleLexerBase`/`RattleParserBase` pair
under `Antlr4ng/`, `CSharp/`, `Cpp/`, `Dart/`, `Go/`, `Java/`, `Python3/`, and
`TypeScript/`, mechanically renamed from the Rust ones) because the Rattle
project's own README says plainly that "Rattle's syntax, type system, MIR,
and standard library all follow Rust's" -- there was no reason to redo
working, portable Rust lexer/parser infrastructure (including its float-
literal and macro-lookahead disambiguation, which already solves exactly the
kind of cross-target portability issues seen elsewhere in this repo) from
scratch. Entry rule: `crate` (same as `rust/`).

**On top of that base, this grammar adds, and verified against real example
`.rt` files fetched from the `anthropics/rattle` repository itself:**
- Contract clauses on a function (or `async` block) signature:
  `requires { P }`, `ensures { P }`, `always { P }`, `total_if { P }`,
  `panics_only_if { P }`, and the `requires io { P }` / `always io { P }` /
  `ensures io { P }` forms that mention a clause's I/O log (`clause` rule).
- A dedicated `prop` rule for the proposition language (AnTT) used inside
  every clause's braces, including: `≡`/`×`/`⊎`/`→` as (in)equality/and/or/
  implies, `λ x. e` lambdas, `elim e [ pat ↦ e | ... ]` eliminators, `(x : T)`
  typed binders, dotted paths (`io.old`, `self.new`), hyphenated identifiers
  (`F-Future`), and juxtaposition as function application.
- `ghost` struct fields (`ghost even: { n % 2 ≡ 0 }`) and `ghost` associated
  items inside an `impl` (`ghost Value = { ℕ };`), both used for `impl Model
  for T` blocks.
- `ghost { from path use name, ... };` as a statement, for importing AnTT
  names into scope.
- A standalone `spec { P }` expression for stating a fact without attaching
  it to a signature.
- `&pin mut` / `pin` as a reference-type and borrow-expression modifier.
- `asm fn` as a function-item qualifier.

**Not covered, or simplified, because no formal grammar for any of this
exists** -- the Rattle GUIDE itself says "the surface language does not
currently have defined semantics" for several of these extensions, and no
EBNF/BNF for AnTT was found anywhere in the repository or linked from it:
- `requires`, `ensures`, `always`, `total_if`, `panics_only_if`, `ghost`,
  `pin`, `elim`, `spec`, `asm`, and `from` are modeled as reserved keywords
  here, even though real Rattle very likely treats most of them as
  *contextual* keywords (usable as ordinary identifiers elsewhere), the way
  Rust itself treats `union` or `dyn`. The one case checked against a real
  example and deliberately **not** reserved is `io`: the clause form `requires
  io { ... }` is modeled as `requires` followed by any plain identifier,
  specifically because the fetched `cat.rt` example uses `io` constantly as
  an ordinary module/function name (`use std::io`, `io::write(...)`) outside
  of clause position.
- The `prop` grammar is deliberately permissive rather than a faithful
  reproduction of AnTT's real grammar and precedence -- it was shaped by
  parsing every proposition in the handful of `.rt` files this grammar was
  checked against (`cat.rt`, `blocks.rt`, plus the `max`/`Even`/`Model`
  snippets from the two READMEs), not from a specification, since none was
  found. Operator precedence between `≡`, `×`, `⊎`, and `→` is a reasonable
  guess (implication loosest, then or, then and, then equality) rather than
  a documented fact.
- `.antt` proof files (a separate file format/language from `.rt` Rattle
  source) are entirely out of scope.
- Attributes themselves (`#[total]`, `#![dialect(Rust)]`, `#![targets(...)]`,
  etc.) need no grammar changes at all -- Rust's own attribute syntax is
  already a generic `path` plus an optional parenthesized token tree, so
  every attribute name mentioned in the Rattle docs parses as ordinary Rust.
- The `Rust` dialect (selected by `#![dialect(Rust)]` or a `.rs` file, per
  the GUIDE) is not distinguished from the base Rattle dialect in this
  grammar -- both parse with the same rules, since the difference the GUIDE
  describes is a semantic one (panics/overflow behavior, droppability), not
  a syntactic one.
- This grammar was verified with Maven (`mvn -pl rattle -am clean test`),
  the same way as every other grammar in this repo; the per-target base
  classes for `Cpp`/`CSharp`/`Dart`/`Go`/`Python3`/`TypeScript`/`Antlr4ng`
  were carried over unchanged in logic from the already-working `rust/`
  grammar's own base classes, but this environment had no `dotnet`/Trash
  toolkit available to additionally run `dotnet trash gen -t CSharp` against
  them the way the contribution guide recommends -- so, unlike the Maven/
  Java path, they are *not* independently build-verified here.

Two of the ten example files (`cat.rt`, `blocks.rt`) are reproduced,
unmodified, from `anthropics/rattle`'s own test corpus
(`rattle/tests/programs/cat/src/main.rt` and
`rattle/tests/programs/blocks/src/main.rt`) under that repository's
Apache-2.0 license; their original `Copyright 2026 Anthropic PBC` /
SPDX header is kept intact in each file.

Entry rule: `crate`.

## Examples

The `examples/` directory contains 10 Rattle programs: the two real,
unmodified test programs just described (`cat.rt`, a byte-exact I/O-contract
copy loop; `blocks.rt`, an `async` block with its own clauses); a `max`
function with an `ensures` clause drawn from the root README; a `ghost`
struct field plus an `impl Model for` block with `ghost` associated items; a
plain `#![dialect(Rust)]` file with no Rattle-specific syntax at all, to
confirm the Rust base still parses on its own; `prove!`/`spec {}` usage
inside a `#[total]` function; a `ghost { from .. use .. };` import together
with an `asm fn`; a trait/enum/`match` example exercising the unmodified
Rust layer more thoroughly; crate-level `#![total]`/`#![targets(...)]`
attributes with `#[never_panics]`/`#[unconfined]` on functions; and a
function using the `total_if`/`panics_only_if` clause forms.
