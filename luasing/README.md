# Luasing Grammar

[Luasing](https://github.com/GMKagravashkelia/Luasing-Compiler) is a compact,
English-like systems programming language compiled directly to native
x86-64 and ARM64 code (Windows PE, UEFI, static Linux ELF, and macOS
Mach-O) by a dependency-free Rust compiler, `lsgc`. Despite the name, it is
not a Lua dialect or a Lua-embedded DSL - it is its own standalone
language, with typed pointers, a heap allocator, records, unions, enums,
aliases, explicit casts, function pointers, and mutable globals. Source
files use the `.lsg` extension
(`.lsgh` for headers).

## Source

https://github.com/GMKagravashkelia/Luasing-Compiler

## Specification

Luasing has no separate formal specification document; its authoritative
reference is the project's own `README.md` and the compiler's source code
(in particular `src/lexer.rs` and `src/parser.rs`), all in the Source
repository above. This grammar was built directly from that lexer/parser
source and from the language's example and test files, not from a derived
summary.

## Notes

This grammar targets the actual concrete syntax implemented by `lsgc` as
confirmed from its lexer and parser source and its example/test files. A few
deliberate simplifications and scope limits, relative to what the real
compiler accepts or rejects, are documented here:

- **Bare trailing-dot real literals are not supported.** The real language
  allows a real literal with no digits after the decimal point, e.g. `1.`.
  That form is lexically ambiguous with the `..` range operator: in `1..5`,
  a lexer that allows a bare trailing dot would read `1.` as a real literal
  (longest match) and then misread the rest as `.5`, instead of the correct
  `1`, `..`, `5`. This grammar requires at least one digit after the decimal
  point (`REAL_LIT` in `LuasingLexer.g4`), so `1..5` lexes correctly as a
  range; write `1.0` instead of `1.` for a real literal with no fractional
  digits.
- **Template literal (`"""..."""`) interpolation is not parsed structurally.**
  The real language allows `{expr}` interpolation (with `\{`/`\}` escapes
  for literal braces) inside triple-quoted strings, where `expr` is an
  arbitrary expression. This grammar matches the whole `"""..."""` literal,
  interpolations included, as a single opaque token rather than parsing the
  interpolated expressions as part of the grammar's expression rules.
- **`include` is modeled as an ordinary top-level statement.** In the real
  compiler, `include "file.lsgh"` lines are expanded by a preprocessing pass
  before lexing, rather than being a parser production; this grammar instead
  parses `include` (and the `include ... as alias` form) directly as a
  top-level declaration, which is sufficient for parsing a single `.lsg` or
  `.lsgh` file on its own without a working set of included headers.
- **Header-only vs. source-only restrictions are not enforced.** A `.lsgh`
  header may only contain a single `namespace` declaration, `global`
  declarations, and bodyless `task` declarations, while a `.lsg` source file's
  tasks must have bodies; the real compiler enforces this depending on which
  kind of file it is parsing. This grammar makes a task body optional
  everywhere and does not distinguish header files from source files, so it
  will accept some header/source mixing that `lsgc` would reject.
- **Chained comparisons are rejected structurally, matching the real
  compiler.** `comparisonExpr` allows at most one comparison operator, so
  `a < b < c` does not parse (the real compiler also rejects this, directing
  users to `&&`).
- **Precedence for the upper expression levels is a documented assumption,
  not independently confirmed.** The real parser's source directly confirms
  that `as` (cast) binds tighter than `*`/`/`/`%`, which bind tighter than
  `+`/`-`, which bind tighter than comparisons. The relative precedence of
  `or`/`and`, the three bitwise operator levels, equality, comparison, and
  shift was not independently confirmed from the parser source actually read;
  this grammar assumes the conventional C-like ordering (`or` loosest, then
  `and`, then `|`, `^`, `&`, then `==`/`!=`, then `<`/`>`/`<=`/`>=`, then
  `<<`/`>>`, then `+`/`-`, then `*`/`/`/`%`, then `as`, then unary operators).
  The English keyword forms `and`/`or` and the symbolic forms `&&`/`||` are
  assumed to share the same precedence as each other.
- **`usize` is intentionally omitted as a type.** It appears in the real
  compiler's source only as a rejected/reserved word, with no evidence it is
  an actual usable type, so it is not included as a type keyword here.
- **Spanish keyword aliases are omitted.** The real compiler recognizes old
  Spanish spellings of several keywords (e.g. `fin`, `si`, `mientras`) only
  to reject them with a hint pointing at the English spelling; since they are
  never valid Luasing, they are not modeled in this grammar.
- **Expression-statement restriction is not enforced.** The real compiler
  only allows a call expression to appear as a standalone statement; this
  grammar allows any expression as a statement, which is a harmless
  over-acceptance for the purpose of parsing valid programs.

Entry rule: `compilationUnit`
