# ZPL Grammar

[ZPL](https://en.wikipedia.org/wiki/Z-level_programming_language) is an
array-processing programming language designed in the 1990s at the
University of Washington by Lawrence Snyder and collaborators (Bradford
Chamberlain, E Christopher Lewis, Calvin Lin, and others) for parallel
scientific computing. Its concrete syntax is Modula-2-like, but its
distinguishing feature is the **region**: a named, rectilinear index set
that is declared once and then used both to shape array declarations and
to scope the statements that operate over them (`[R] A := B;`). ZPL also
provides array operators built around regions, such as the directional
reference operator (`@`), the flood operator (`>>`), and the reduction
operator (`<<`).

## Source

[University of Washington ZPL project](https://research.cs.washington.edu/zpl/)
and the [University of Texas at Austin mirror of the ZPL manuals](https://www.cs.utexas.edu/~lin/)
(Calvin Lin, one of ZPL's original designers, moved to UT Austin and
continued to host the documentation there).

## Specification

- [ZPL Language Reference Manual (UT Austin, table of contents)](https://www.cs.utexas.edu/~lin/zpl-manual/node1.html) --
  the full BNF-ish reference manual, including the ["ZPL Syntax"](https://www.cs.utexas.edu/~lin/zpl-manual/node100.html)
  grammar summary page, the [Regions](https://www.cs.utexas.edu/~lin/zpl-manual/node22.html)
  chapter, the [Reductions and Scans](https://www.cs.utexas.edu/~lin/zpl-manual/node47.html)
  chapter, the [Compound Statements](https://www.cs.utexas.edu/~lin/zpl-manual/node70.html)
  overview, and the [Program Structure](https://www.cs.utexas.edu/~lin/zpl-manual/node94.html) /
  [ZPL Module](https://www.cs.utexas.edu/~lin/zpl-manual/node95.html) chapters.
- [UW ZPL Reference index](https://research.cs.washington.edu/zpl/reference/reference.html),
  including the worked ["Grid Dimensions"](https://research.cs.washington.edu/zpl/reference/griddimensions.html)
  example program that `examples/example3.zpl` is modeled on.
- Bradford Chamberlain's dissertation, Chapter 2, "Regions and the ZPL
  Language" (<https://research.cs.washington.edu/zpl/ChamberlainChapterTwo.pdf>),
  which is the primary source for this grammar's control-flow, operator,
  and procedure syntax (Listings 2.2-2.5 and Section 2.4's `@`/flood/
  reduction examples) since the reference manual's own node pages mostly
  describe syntax in prose rather than runnable code.

All of the pages/PDF above were fetched while writing this grammar and are
saved locally under `docs/` (`node1.html`, `node22.html`, `node47.html`,
`node70.html`, `node94.html`, `node95.html`, `node100.html`,
`reference.html`, `griddimensions.html`, `ChamberlainChapterTwo.pdf`) per
this repository's convention of keeping a local copy of any documentation a
grammar was built against.

## Notes

This grammar covers ZPL's program/procedure structure, `config var`/`var`/
`region`/`direction`/`constant`/`type`/`extern` declarations, region-scoped
statements (`[R] stmt;`, including dynamic/anonymous region literals like
`[1..n, 1..n] stmt;`), the standard control statements (`if`/`elsif`/`else`,
`while`, `for ... to/downto ... by ... do`, `repeat`/`until`), procedures
and prototypes (including `var` reference parameters and `extern`
declarations for C interop), and the array operators most central to ZPL's
identity: the directional reference operator (`@`, including the wrap
variant `@^`), the flood operator (`>>[Region] expr`), and the reduction
operator (`op<<[Region] expr`, including full reductions to a scalar).

A few less load-bearing corners of the language are intentionally not
modeled, to keep the grammar's scope manageable:

- **Scans** (`op>>` suffix form, as opposed to the flood operator's prefix
  `>>`) and the **remap operator** (`A#[B,C]`) are not implemented. The
  reference manual's own prose descriptions of these (nodes 47-50) gave
  only one code example each, and neither construct was needed to satisfy
  this repository's example-coverage requirements.
- The `with`/`without` region-scope qualifiers (`[R with x]`) are parsed
  syntactically but their semantics are not otherwise modeled (there is no
  semantic analysis in this grammar at all, as is typical for this
  repository).
- `wrap`/`reflect` statements are accepted with a generic
  `IDENT(args)`-style call syntax; the manual did not give a worked code
  example for either, so their exact argument grammar is a best-effort
  guess based on the surrounding I/O-statement conventions.

Comments follow the two forms documented on
[node4 "Comments"](https://www.cs.utexas.edu/~lin/zpl-manual/node4.html):
line comments starting with `--` and block comments delimited by `/*` and
`*/`.

Entry rule: `program`
