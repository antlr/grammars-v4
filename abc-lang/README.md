# ABC Grammar

[ABC](https://en.wikipedia.org/wiki/ABC_(programming_language)) is a
general-purpose teaching/programming language designed in the 1980s at
[CWI](https://www.cwi.nl/) (Centrum Wiskunde & Informatica) in Amsterdam by
Leo Geurts, Lambert Meertens and Steven Pemberton. ABC emphasised simplicity
and readability: indentation-delimited blocks instead of `begin`/`end` or
braces, `HOW TO` procedure/function/predicate definitions, built-in compound
data types (lists, tables/dictionaries and texts), and no fixed-size integer
or declaration requirements. ABC is historically significant as the direct
predecessor of, and a major syntactic influence on,
[Python](https://en.wikipedia.org/wiki/Python_(programming_language)) --
Guido van Rossum worked on the ABC implementation at CWI before designing
Python, and carried over indentation-based blocks and much of ABC's overall
feel.

This directory is named `abc-lang` (rather than `abc`) because this repo
already has an unrelated top-level `abc/` grammar for
[ABC music notation](https://en.wikipedia.org/wiki/ABC_notation) files.

## Source

CWI's ABC project pages: https://homepages.cwi.nl/~steven/abc/

## Specification

The ABC Programmer's Handbook (L. Geurts, L. Meertens, S. Pemberton),
the authoritative reference for ABC's syntax and semantics:
https://homepages.cwi.nl/~steven/abc/programmers/handbook.html

Relevant chapters used while writing this grammar:
- Description of ABC (full syntax/semantics): https://homepages.cwi.nl/~steven/abc/programmers/description.html
- Appendix 1: ABC Quick Reference (compact syntax summary): https://homepages.cwi.nl/~steven/abc/programmers/appendix1.html
- Examples of ABC: https://homepages.cwi.nl/~steven/abc/programmers/examples.html
- Using ABC: https://homepages.cwi.nl/~steven/abc/programmers/using.html

Local copies of all five pages (fetched while building this grammar, in
case the CWI site changes or becomes unavailable) are saved under
[`docs/`](docs/).

## Notes

- Indentation is tracked by synthesizing `INDENT`/`DEDENT` tokens in a lexer
  base class (`abcLangLexerBase`), following the same approach this repo's
  `python/python3` grammar uses for Python's (ABC-derived) indentation
  rules. Because that base class is target-specific code (provided here for
  `CSharp` and `Java`), `desc.xml` deliberately lists only those two
  targets, the same narrowing `haskell/desc.xml` uses for the same reason.
- The grammar covers the core of the language described in the handbook:
  `HOW TO` command/function/predicate definitions, `PUT`, `IF`, `SELECT`/
  `ELSE`, `WHILE`, `FOR ... IN`, `WRITE`, `REPORT`, `RETURN`, `INSERT`/
  `REMOVE`/`DELETE`, `CHECK`, `PASS`, `QUIT`, `SET RANDOM`, `READ`, texts,
  lists, tables, ranges, and the quantifiers `SOME`/`EACH`/`NO ... HAS`.
- ABC's call syntax for a user-defined `HOW TO` mixes literal keyword
  words and parameter expressions freely (e.g. `PUSH value ON stack`, or
  `a subset b` for a predicate). This is inherently context-sensitive (it
  depends on which `HOW TO` template is in scope) and ABC's own
  implementation resolves it with a symbol table, not purely by grammar.
  This grammar instead parses such a call permissively as a name followed
  by zero or more expressions (`userCommand`, `nameOrCall`), which accepts
  the real syntax but does not itself group the words/arguments exactly
  the way a given template would -- see `abcLangParser.g4` for details.
- Text interpolation with backquotes (e.g. `` 'altitude is `a/1e3` km' ``,
  where the backquoted expression is evaluated and spliced into the text)
  is not parsed as a nested expression; the backquoted content is treated
  as literal text. This is a known simplification.
- Refinements (the `KEYWORD:`/`name:` sub-definitions that may follow a
  `HOW TO`'s main body) and `SHARE` declarations are not implemented, since
  they are not needed to cover the constructs exercised by the examples.

Entry rule: `program`
