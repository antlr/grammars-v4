# GolfScript Grammar

[GolfScript](https://esolangs.org/wiki/GolfScript) is a stack-based,
concatenative esoteric programming language designed by Darren Smith for
code golf: programs are extremely terse sequences of integers, strings,
blocks, arrays, identifiers, and single-character builtin operators that
operate on an implicit stack.

## Source

* [GolfScript on Esolang Wiki](https://esolangs.org/wiki/GolfScript)
* [golfscript.com](https://www.golfscript.com/golfscript/)

## Specification

* [GolfScript syntax reference](https://www.golfscript.com/golfscript/syntax.html)

## Notes

This grammar models only the lexical/syntactic token structure that the
official GolfScript tokenizer describes (words, numbers, single- and
double-quoted strings, `#` line comments, and single-character operator
tokens), plus the nesting of `{ ... }` blocks and `[ ... ]` arrays. It does
not implement any stack-based runtime semantics (push/pop behavior,
variable binding, block execution, Ruby `eval` of string contents, etc.) —
those are out of scope for a grammar whose job is to recognize GolfScript
source text, not to execute it.

Per the official syntax page, the tokenizer treats an optional leading `-`
as part of an integer literal itself (so `5-3` lexes as the integer `5`
followed by the integer `-3`, not as subtraction of `3` from `5`); this
grammar's `INT` rule mirrors that behavior. Single-quoted strings only
recognize `\\` and `\'` as escapes; double-quoted strings allow a backslash
to escape any following character, matching the Ruby-style string parsing
the official page describes. Every other builtin-operator punctuation
character (`; . \ @ ! \` ~ , & | ^ $ ( ) + - * / % < > = ? :`) is lexed as
a single generic operator token, since GolfScript's own tokenizer treats
"everything else" as one-character tokens.

Entry rule: `program`
