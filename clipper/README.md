# CA-Clipper Grammar

[CA-Clipper](https://en.wikipedia.org/wiki/Clipper_(programming_language)) is a
compiled, dBASE-compatible programming language and development tool for
DOS, widely used from the late 1980s through the 1990s to build xBase
database applications. Clipper programs (`.prg` source files) are organized
into `FUNCTION`/`PROCEDURE` blocks, use memory-variable assignment with the
`:=` operator, and include database commands such as `USE`, `GO`, and
`SEEK` that are native statements rather than library calls.

## Source

Computer Associates (CA-Clipper) is no longer maintained; the language lives
on today primarily through [Harbour](https://harbour.github.io/), an
actively maintained, largely source-compatible successor/superset compiler
for the same dialect.

## Specification

[Harbour's Clipper 5.3 Reference Guide](https://harbour.github.io/doc/clc53.html)
is the authoritative, actively hosted reference for the classic CA-Clipper
5.x dialect that this grammar targets: statements (`FUNCTION`, `PROCEDURE`,
`IF`, `DO WHILE`, `FOR`, `DO CASE`, `LOCAL`/`STATIC`/`PRIVATE`/`PUBLIC`),
operators (`:=`, `&`, `.AND.`/`.OR.`/`.NOT.`), and database commands
(`USE`, `GO`, `SEEK`, `APPEND BLANK`, `REPLACE`). A full copy of this page
has been saved locally at [`docs/clc53.html`](docs/clc53.html).

## Notes

This grammar targets the **classic CA-Clipper dialect** (CA-Clipper 5.2/5.3,
as documented by the Harbour project's Clipper 5.3 Reference Guide above),
not Harbour's own later language extensions (`CLASS`/`ENDCLASS` OOP syntax,
`SWITCH`, `HB_` prefixed built-ins, etc.) -- see the separate `harbour/`
grammar in this repository for a grammar that covers those Harbour-specific
additions.

Scope limitations of this grammar:

* The CA-Clipper preprocessor (`#define`, `#command`, `#translate`,
  `#include` and `.ch` header expansion) is not modeled; input is assumed to
  already be preprocessed/plain source, which is standard for a single
  context-free ANTLR4 grammar over this language (the same approach the
  `harbour/` grammar in this repo takes).
* Bracket-delimited string literals (`[like this]`) are intentionally not
  supported, since they are genuinely ambiguous with array-subscript syntax
  (`a[1]`) at the lexical level in real CA-Clipper; only `"..."` and `'...'`
  string literals are recognized.
* Date literals are recognized in the unambiguous, Harbour-compatible
  `{^yyyy-mm-dd}` / `{^yyyy/mm/dd}` bracket-caret form. The older
  `{mm/dd/yy}` form is not modeled because it is lexically identical to an
  array literal containing a division expression in real CA-Clipper (a
  well-known ambiguity in the language itself, not just this grammar).
* `*`-prefixed full-line comments (the classic dBASE/Clipper convention) are
  recognized only when the `*` is the first non-blank token of a line other
  than the very first line of the file; see the comment on the
  `STAR_COMMENT` lexer rule in `clipper.g4` for the exact reasoning. Start a
  file with a `//` comment instead of a `*` comment if one is needed on the
  very first line.
* Alias-qualified expressions (`alias->field`, `(alias)->field`) and the
  `@...SAY`/`@...GET` screen commands are not modeled; they are common CA-
  Clipper features left for a future extension of this grammar.

Entry rule: `program`
