# Blood Grammar

[Blood](https://blood-lang.org/) is an early pre-alpha, memory-safe,
garbage-collector-free compiled programming language from
[anomaly](https://anoma.ly) that compiles to native code and WebAssembly. It
borrows without lifetime annotations, has typed effects (`needs`/`fails`
clauses on functions), built-in model checking and property testing
(`verify.spec`, `test`), and a native UI library.

## Source

[github.com/anomalyco/blood](https://github.com/anomalyco/blood) is the
compiler, standard library, and editor-support source. The `blood-lang.org`
homepage links only a changelog, so the repository is the primary source for
this grammar.

## Specification

Blood has no published formal grammar or language reference page on
`blood-lang.org` itself; its homepage (<https://blood-lang.org/>) links only
a changelog. The closest things to a specification live in the GitHub
repository:

- [`skills/blood/SKILL.md`](https://github.com/anomalyco/blood/blob/HEAD/skills/blood/SKILL.md)
  and [`skills/blood/references/language.md`](https://github.com/anomalyco/blood/blob/HEAD/skills/blood/references/language.md) —
  prose description of syntax and semantics.
- [`editors/tree-sitter/grammar.js`](https://github.com/anomalyco/blood/blob/HEAD/editors/tree-sitter/grammar.js) —
  the most complete machine-readable grammar (used as the primary reference
  for this ANTLR grammar).
- [`editors/textmate/blood.tmLanguage.json`](https://github.com/anomalyco/blood/blob/HEAD/editors/textmate/blood.tmLanguage.json) —
  token-level regexes for comments, strings, numbers, and operators.

## Notes

Blood is pre-1.0 and still changing; this grammar covers the core surface
syntax seen in the homepage's own example snippets and in the references
above: items (`fn`, `struct`, `enum`, `trait`, `impl`, `const`, `type`,
`test`, `service`, `layer`, `namespace`), attributes (`@name(...)`),
generics, effect clauses (`needs`/`fails`/`where`/`requires`/`ensures`),
`let`/`defer` statements, the full expression/operator precedence chain
(including `is`, `??`, ranges, and bitwise operators), struct/enum literals
and patterns, and `match`/`if`/`while`/`for`/`loop`/`try`/`catch` control
flow. `scope`, `fork`, `all`, `race`, `race_ok`, `with_timeout`, and
`provide` are deliberately *not* reserved keywords here — the real compiler
treats them as contextual words, and this grammar parses their block-taking
forms (e.g. `fork { ... }`, `provide { Layer } { body }`) generically as a
call expression followed by one or more trailing blocks.

Known simplifications, since no formal grammar exists to check against:

- String interpolation (`"$name"`, `"${expr}"`) is tokenized as an opaque
  string literal; the embedded expressions are not parsed as expressions.
- Raw strings (`r"..."`, `r#"...#"`, etc.) are supported for 0–3 leading
  `#` delimiters, not an arbitrary count.
- Blood is largely newline-sensitive (statements are newline-separated, with
  `;` optional, and the real parser guards certain line-leading tokens like
  `[` and `(` against being treated as a continuation of the previous line).
  This grammar treats newlines as insignificant whitespace instead, which is
  simpler but means it does not reproduce the real compiler's
  automatic-statement-termination rules.
- Generic call syntax (`f<T>(x)`) and `match`/`if`/`while`/`for` subjects
  that look like the start of a struct literal (`m { ... }`) are
  disambiguated using ANTLR's adaptive lookahead rather than a dedicated
  "no struct literal in condition position" grammar, as real Rust-family
  grammars use; this matches all example inputs here but is not guaranteed
  for every program.

Entry rule: `sourceFile`
