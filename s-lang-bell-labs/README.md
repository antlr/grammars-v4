# S Grammar

[S](https://en.wikipedia.org/wiki/S_(programming_language)) is the statistical
programming language designed by John Chambers, Rick Becker and Allan Wilks at
Bell Labs, starting around 1975-1976, with a first working implementation
running in 1976. It was built as an interactive language and environment for
data analysis and statistical graphics, and went through several well-known
eras ("Old S" / the 1984 "Brown Book", the 1988 "New S" / "Blue Book" with S3
classes, and 1998's S4 class system described in "Programming with Data",
sometimes called the "White Book"). Bell Labs later licensed S commercially as
S-PLUS. S is historically important in its own right as the common ancestor
of today's [R](https://en.wikipedia.org/wiki/R_(programming_language))
language: R's own FAQ describes R's design as "heavily influenced by" S
(Becker, Chambers & Wilks), and the R Language Definition calls R "a dialect
of S."

This grammar targets **classic S** — the "New S" / S3 / S4 era syntax
described above — not R. This repository already has a separate, actively
maintained `../r/` grammar for R itself; the two languages share closely
related surface syntax (S is the language R's grammar was cloned from), but
they have diverged in real ways, and this grammar is deliberately scoped to S
on its own terms rather than being a copy of `r/R.g4`. See "Differences from
this repository's `r/` grammar" below for specifics.

This directory is named `s-lang-bell-labs` rather than the shorter `s`,
even though no top-level `s/` directory currently exists in this repository,
in order to avoid two kinds of future ambiguity: (1) a bare `s/` is too
generic a name in a repository with nearly 300 grammar directories and
invites confusion with any later addition that might also reasonably be
called "S" or live under an `s*` prefix, and (2) it specifically disambiguates
this grammar from [S-Lang](https://en.wikipedia.org/wiki/S-Lang), an unrelated
scripting/extension language (used by e.g. `slrn` and `jed`) that is a
plausible future addition to this same repository under a name like `s-lang`.

## Source

[Bell Labs](https://www.bell-labs.com/) (then part of AT&T, now part of
Nokia) is the language's origin. Note: the Bell Labs site's own
`/about/history/` page was not usable as a link for this README — it
redirects to `nokia.com/bell-labs/about/history/`, which returned an HTTP 403
when checked — so it is not cited here as a working link; the Bell Labs
homepage above does resolve and is used instead.

## Specification

There is no single canonical online spec for S the way there is for many
languages — the authoritative references are a sequence of books ("The New S
Language", 1988; "Statistical Models in S", 1992; "Programming with Data",
1998), none of which have an official, freely-available online edition this
grammar could be checked against page-by-page. In their place, this grammar
was checked against descriptions of S syntax and semantics in:

* The [Wikipedia "S (programming language)" article](https://en.wikipedia.org/wiki/S_(programming_language)),
  for the language's history, era-by-era feature set (assignment operators,
  S3/S4 classes, model formulas), and bibliography.
* The [R FAQ, section 3 "R and S"](https://cran.r-project.org/doc/FAQ/R-FAQ.html),
  which documents the syntactic and semantic relationship between R and S
  (the FAQ R and S Foundation maintain to describe exactly this relationship).
* The [R Language Definition](https://cran.r-project.org/doc/manuals/r-release/R-lang.html),
  whose introduction states "The R language is a dialect of S" and which
  documents assignment, control flow, function definitions, and indexing
  that both languages share, since R's manual is the most detailed openly
  available description of this shared syntactic core.

All three links above were fetched and confirmed to resolve while writing
this README.

## Differences from this repository's `r/` grammar

This grammar is a separate, from-scratch `.g4` for classic S, not a copy of
`r/R.g4`. Notable differences, besides the obvious ones (no R-specific
namespace operators `::`/`:::`, no R's "complete object" `NULL` quirks, no
modern R-only syntax like the pipe operator `|>` or raw strings):

* **`_` as an assignment operator.** Classic (pre-1988) S used `_` as an
  assignment operator (alongside `<-`), which meant `_` could *not* be used
  inside identifiers. R dropped this and instead allows `_` as an ordinary
  identifier character. This grammar follows classic S: `_` is lexed as the
  assignment operator `UNDERSCORE`, and `IDENTIFIER` does not include `_`.
* **Newline handling.** R's grammar in this repository (`r/R.g4` +
  `r/RFilter.g4`) implements R/S's real behavior where a bare newline can
  terminate a statement depending on whether the preceding expression is
  "complete." This grammar simplifies that away: newlines are treated as
  insignificant whitespace, and `;` is the statement separator. This is a
  deliberate scope reduction, documented here and in the comments at the top
  of `S.g4`, not an oversight.
* **No S4/S3 class-definition keywords** (`setClass`, `setGeneric`,
  `setMethod`, `UseMethod`, and friends) are *not* built into the grammar as
  keywords, since in both S and R these are ordinary function calls, not
  language syntax — exactly as `r/R.g4` also treats them.
* **Model formulas** (`~`) are included as a first-class expression form
  (prefix `~ x + y` and infix `y ~ x1 + x2`), since formulas are a
  long-standing, distinguishing feature of the S/S3 statistical-modeling
  idiom (used by functions like `lm()`), carried over into R.

## Notes

* Comments run from `#` to end of line.
* Numeric literals support decimals and exponent notation (e.g. `1.5e-3`).
* Strings may use single or double quotes, with backslash escapes.
* `c()`, `list()`, and ordinary function calls (`sqrt(x)`, `length(x)`, etc.)
  require no special grammar support — they parse as plain function calls.
* Both single-bracket indexing (`x[i]`) and double-bracket indexing
  (`x[[i]]`), plus `$` component access, are supported as expression forms.
* `%op%`-style user-defined infix operators (including the built-in `%%`
  modulo and `%/%` integer-division operators) are lexed generically as
  `'%' ~[%\r\n]* '%'`, matching the real S/R convention that any text
  between a pair of `%` characters names a user-definable infix operator.
* Right-assignment (`->`, `->>`) and the "superassignment" operators
  (`<<-`, `->>`) are included for completeness even though the example
  corpus emphasizes the far more common `<-`/`_`/`=` forms.

Entry rule: `program`
