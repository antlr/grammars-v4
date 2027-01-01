# Scheme Grammar

[Scheme](https://www.scheme.org/) is a minimalist, statically-scoped dialect of
Lisp first described in 1975 and standardized since. It is widely used for
teaching, research, and extension/scripting languages (it is, for example, the
ancestor of Racket and of GNU Guile's scripting language).

This grammar targets **R7RS-small** (2013), the most widely implemented
current revision of the language's official standard.

## Source

[scheme.org](https://www.scheme.org/) — community hub for the Scheme
programming language, with links to implementations, standards, and SRFIs.

## Specification

[Revised^7 Report on the Algorithmic Language Scheme (R7RS-small)](https://small.r7rs.org/)
— the archived working-group site for R7RS, hosting the final ratified report
(PDF and TeX source) and the editorial errata. The final report PDF itself is
linked from that page's "Final Reports" section.

## Notes

This is a syntactic (non-macro-expanding) grammar: it parses the surface
grammar of R7RS-small — datums (booleans, numbers, strings, characters,
symbols, lists, dotted pairs, vectors, bytevectors), `quote`/`quasiquote`/
`unquote`/`unquote-splicing` (both the `'`/`` ` ``/`,`/`,@` reader shorthand and
the `(quote ...)`/`(quasiquote ...)`/`(unquote ...)`/`(unquote-splicing ...)`
long forms), and the standard special forms (`define`, `define-values`,
`define-record-type`, `define-syntax`, `let-syntax`/`letrec-syntax`, `lambda`,
`if`, `set!`, `let`/`let*`/`letrec`/`letrec*`/named `let`, `let-values`/
`let*-values`, `cond`, `case`, `and`, `or`, `when`, `unless`, `do`, `begin`,
`delay`/`delay-force`) — without expanding `define-syntax`/`syntax-rules`
macros or giving any form semantic meaning. Bodies of `syntax-rules` templates
and patterns are accepted as generic nested lists, since they are themselves
just data.

Both `(` `)` and `[` `]` are accepted interchangeably as list delimiters
(a common, though not universally required, Scheme reader convention), and
bracket matching between the two is not enforced structurally.

Known scope limitations:

* Datum comments (`#;<datum>`, which cause the reader to skip the next datum)
  are not implemented.
* Block comments (`#| ... |#`) are matched non-recursively, so a nested block
  comment inside another block comment will not round-trip correctly, even
  though R7RS requires nesting.
* Full numeric tower syntax (complex numbers, arbitrary radix prefixes
  combined with exactness prefixes, etc.) is only partially covered; integers,
  decimals, simple exponents, and ratios are supported.

Entry rule: `program`
