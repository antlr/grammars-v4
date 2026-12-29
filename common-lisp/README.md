# ANSI Common Lisp Grammar

[Common Lisp](https://en.wikipedia.org/wiki/Common_Lisp) is a dialect of the
Lisp programming language, standardized by ANSI as INCITS 226-1994 (R2004).
It supports procedural, functional, and object-oriented programming, and is
distinguished among Lisps by its large standard library, condition system,
and the Common Lisp Object System (CLOS).

This grammar parses the **reader syntax** shared by Common Lisp source code:
s-expressions (atoms, lists, dotted pairs), strings, numbers (integers,
ratios, floats, radix literals), and the standard reader macros, including:

* `#(...)` vector literals
* `#'symbol` function references
* `` ` `` / `,` / `,@` quasiquote, unquote, and unquote-splicing
* `#\x` character literals (including named characters like `#\Space` and
  escaped delimiters like `#\(`)
* `#| ... |#` block comments and `;` line comments
* `:foo` keyword symbols
* `pkg:sym` / `pkg::sym` package-qualified symbols
* `|Foo Bar|` pipe-escaped symbols
* `#*101010` bit-vector literals
* `#:foo` uninterned symbols
* `#.(form)` read-time evaluation
* `#+feature` / `#-feature` read-time feature conditionals
* `#b` / `#o` / `#x` / `#<n>r` radix-prefixed numbers
* `#c(...)` complex numbers

Entry rule: `program`

## Source

[About the Common Lisp HyperSpec](http://www.lispworks.com/documentation/HyperSpec/Front/Help.htm)
— explains the HyperSpec's relationship to the standard: it is derived from
the final X3J13 committee draft of ANSI INCITS 226-1994 (R2004), "American
National Standard for Information Systems — Programming Language — Common
Lisp" (formerly ANSI X3.226-1994). ANSI's own site (ansi.org) blocks
automated/non-browser requests (confirmed returning HTTP 403 here), so this
page is linked instead as a reachable, authoritative description of the
standard's origin.

## Specification

The normative text of the standard is not freely republished by ANSI, but its
contents are made freely available online as the **Common Lisp HyperSpec**,
derived from the X3J13 committee's draft and cross-referenced with the
published standard:

* [Common Lisp HyperSpec](http://www.lispworks.com/documentation/HyperSpec/Front/index.htm)
  — see in particular
  [Chapter 2, "Syntax"](http://www.lispworks.com/documentation/HyperSpec/Body/02_.htm),
  which specifies the reader algorithm and all of the reader macro characters
  this grammar implements.

## Notes

* This grammar covers the **reader** grammar of Common Lisp — the syntax every
  conforming form must satisfy before it is ever macro-expanded or evaluated.
  It does not encode the semantics of any particular special operator, macro,
  or function (`defun`, `let`, `cond`, `loop`, etc.); those are ordinary lists
  as far as the reader (and this grammar) is concerned, and they are
  recognized here simply as symbols heading a list, exactly like any other
  function or macro call.
* This differs in scope from the repository's existing generic `lisp/`
  grammar, which implements the minimal, idealized "LISP" BNF grammar found
  in textbook/encyclopedia treatments (lowercase-only atomic symbols, no
  reader macros, no strings, no numbers beyond a single digit, no comments).
  That grammar is a simplified teaching grammar for classic LISP, not a
  parser for real Common Lisp source. This `common-lisp/` grammar instead
  targets the actual ANSI Common Lisp reader syntax used by real `.lisp`
  source files, including the CL-specific reader macros listed above that
  the `lisp/` grammar does not attempt.
* `#| ... |#` block comments are **not** treated as nesting in this grammar
  (the lexer rule matches up to the first `|#`), even though the Common Lisp
  reader does support nested block comments. Nested block comments are
  uncommon in practice; splitting them is left as a possible future
  improvement.
* Reader-syntax features that are rare and were left out of this grammar for
  scope reasons: `#A` array literals, `#S` structure literals, `#n=` / `#n#`
  circular-structure labels, and `#\` backslash-escaped characters inside
  ordinary symbols. None of these are required to parse ordinary Common Lisp
  source code exercising `defun`, `let`/`let*`, `cond`/`if`, `quote`/
  `quasiquote`, keyword arguments, vectors, or package-qualified symbols, all
  of which are exercised by the examples in `examples/`.
* Common Lisp's reader is case-converting by default (symbols are upcased
  unless escaped) and is customizable via `*readtable*`; this grammar treats
  symbol text as opaque token text and does not perform case conversion,
  since that is a reader *semantic*, not a syntactic matter for the parser.
