# S-Lang Grammar

[S-Lang](https://en.wikipedia.org/wiki/S-Lang) is John E. Davis's
embeddable, C-like interpreted extension/scripting language. It was
designed to be compiled into applications to provide a configurable,
scriptable extension layer, and it is best known as the scripting
language embedded in the `slrn` newsreader and the `jed`/`xjed` text
editor, as well as being used by a number of other terminal and library
projects (e.g. `S-Lang`'s own terminal/screen-management library is used
by programs such as `mutt`, in some configurations, and by `slrn` itself).

S-Lang's surface syntax is deliberately C-like: curly-brace blocks,
C-style `if`/`else`, `while`, `do`/`while`, and `for` loops, `/* */`
block comments, and `define name(args) { ... }` function definitions —
plus S-Lang-specific constructs such as `variable` declarations,
`foreach`, `struct { ... }` records, `typedef struct { ... } Name;`,
and `%` as the line-comment character (not `/`, `//`, or `#`).

## Not to be confused with `../s-lang-bell-labs/` or `../r/`

This repository has **three** grammar directories whose names could be
confused with one another, for three languages that are otherwise
completely unrelated:

* **`slang/` (this directory)** — John E. Davis's S-Lang, described
  above: a C-like interpreted extension language first released in the
  early 1990s, used to script `jed` and `slrn`.
* **[`../s-lang-bell-labs/`](../s-lang-bell-labs/)** — the Bell Labs
  statistical programming language "S", designed by John Chambers, Rick
  Becker, and Allan Wilks starting around 1975-1976. That directory is
  deliberately named `s-lang-bell-labs` rather than the shorter `s` or
  `s-lang` specifically to avoid being confused with *this* grammar — see
  that directory's own README for the full history. Despite the similar
  name, Bell Labs' "S" and Davis's "S-Lang" are unrelated languages from
  unrelated projects that happen to share a near-identical name purely by
  coincidence of English abbreviation (both shortened "S" + something to
  a name containing "S-Lang"/"S language").
* **[`../r/`](../r/)** — R, the language descended from (and largely
  syntax-compatible with) Bell Labs' S, not from S-Lang. R is "a dialect
  of S" (per the R Language Definition), with no relationship to S-Lang
  beyond the coincidental similarity of names.

In short: **S-Lang (this grammar) is not S, and S is not R, and none of
the three share code, history, or syntax beyond surface-level
C-family/S-family resemblance.** If you are looking for the statistical
language commonly called "S" or "S-PLUS", or for R, see the other two
directories instead.

## Source

[The S-Lang home page](https://www.jedsoft.org/slang/) (jedsoft.org),
maintained by John E. Davis, the language's author.

## Specification

* [S-Lang documentation index](https://git.jedsoft.org/slang/docs.html) —
  the project's own documentation hub, linking to the library reference
  and the language guide.
* [A Guide to the S-Lang Language](https://git.jedsoft.org/slang/doc/html/slang.html) —
  the full HTML language guide (functions, control flow, data types,
  structs, arrays, etc.) that this grammar was checked against.
* [The S-Lang PDF reference](https://lists.jedsoft.org/slang/doc/pdf/slang.pdf) —
  a PDF edition of the S-Lang library/language reference.

All three links above were fetched and confirmed to resolve while writing
this README. Local copies of all three are saved in [`docs/`](docs/)
(`docs.html`, `slang-manual.html`, and `slang.pdf` respectively), per this
repository's convention of keeping a local copy of any documentation a
grammar was built against.

## Notes

* Comments: `%` runs to the end of the line; `/* ... */` block comments
  are also supported, as in C. Block comments do not nest.
* `variable` declares one or more variables, optionally initialized:
  `variable x = 1, y = 2;`. `static`, `private`, and `public` may prefix
  a declaration to set its scope/visibility.
* Functions are defined with `define name(args) { ... }`; there is no
  separate function-prototype/declaration form in this grammar.
* `foreach` is modeled in its two common forms: `foreach array { ... }`
  (iterating with the implicit `$1` stack-reference variable inside the
  loop body) and `foreach array using (...) { ... }` (the "using" clause
  that names which association — keys, values, or both — to iterate
  over for associative arrays).
* Arrays are supported both as literals (`[1, 2, 3]`) and as typed
  allocations (`Double_Type[3, 3]`, `String_Type[10]`); both forms parse
  through the same indexing/call-like expression syntax, since S-Lang
  itself treats a typed allocation as an ordinary indexing expression on
  a type name.
* Structs are supported both as anonymous literals
  (`struct { x, y }`) and via `typedef struct { ... } Name;`, with `.`
  for field access (`point.x`).
* The real S-Lang modulo operator is the keyword `mod` (e.g. `x mod y`),
  not `%` — `%` is reserved for line comments, so this grammar does not
  define a `%` binary operator.
* Function references use `@name` or `&name` (S-Lang supports both
  forms for referencing a function by name, e.g. for passing it as a
  callback).
* This grammar intentionally does not attempt S-Lang's full namespace
  syntax, type-cast/annotation forms beyond simple typed-array
  allocation, or the full stack-manipulation idiom set; it focuses on
  the everyday scripting subset exercised by the example corpus in
  `examples/`.

Entry rule: `program`
