# RPL Grammar

[RPL](https://en.wikipedia.org/wiki/RPL_(programming_language)) (Reverse
Polish Lisp) is HP's stack-based, postfix programming language used
internally by the HP-28, HP-48, HP-49, and HP-50 series scientific/graphing
calculators. An RPL program is delimited by `<< ... >>` and operates by
pushing values and operators onto a stack left-to-right (reverse Polish
notation); it also provides Lisp-like features such as local variable
binding, lists, and symbolic/structured control-flow words (`IF`/`THEN`/
`ELSE`/`END`, `CASE`/`THEN`/`END`, `FOR`/`NEXT`, `START`/`NEXT`, `WHILE`/
`REPEAT`/`END`, `DO`/`UNTIL`/`END`).

## Source

[Hewlett-Packard](https://www.hp.com/) calculator division (HP-28/48/49/50
series).

## Specification

[HP 48gII / 49g+ Advanced User's Reference Manual](https://literature.hpcalc.org/official/hp49gplus48gii-aur-en.pdf)
(the official HP reference for RPL's programming model, control
structures, and command set; also mirrored in this grammar's `docs/`
directory as `aur-en.pdf`). The community-written
[Introduction to RPL](https://literature.hpcalc.org/community/intro-rpl.pdf)
is a useful secondary tutorial-style reference, but it was not downloaded
into `docs/` because of its size (over 80MB); it was only used for a quick
cross-check and both links were verified to resolve with an HTTP 200 at
the time this grammar was written.

## Notes

This grammar covers the core RPL surface syntax used in calculator
programs:

* Programs delimited by `<< ... >>` (ASCII stand-ins for the calculator's
  special left/right double-angle characters).
* Postfix evaluation: numbers, strings, quoted names (`'NAME'`), and
  words/operators are simply a flat sequence of objects pushed
  left-to-right; this grammar parses that sequence structurally but does
  not attempt to model the runtime stack effects of any particular word.
* Local variable binding with `-> name1 name2 ... << ... >>`.
* List literals with `{ ... }`.
* `IF`/`THEN`/`ELSE`/`END` and `CASE`/`THEN`/`END` (with a final default
  clause before the closing `END`).
* `FOR`/`NEXT`, `FOR`/`STEP`, `START`/`NEXT`, and `START`/`STEP` loops.
* `WHILE`/`REPEAT`/`END` and `DO`/`UNTIL`/`END` loops.
* Strings (`"..."`), quoted names (`'NAME'`), and numbers with optional
  sign/decimal/exponent.
* Common stack words (`DUP`, `SWAP`, `DROP`, `ROT`, `OVER`, `STO`, `RCL`,
  etc.) are not individually enumerated as keywords; like all other
  command/variable names, they lex as a generic `IDENTIFIER`, since RPL's
  command set is large (hundreds of built-in words across math, stack,
  string, list, and I/O libraries) and not meaningfully distinguishable
  from user-defined names at the grammar level.
* Keywords (`IF`, `THEN`, `FOR`, etc.) are matched case-insensitively, but
  only when they appear as a complete, standalone word — a longer
  identifier such as `FORMAT` is not split into the keyword `FOR` plus a
  suffix.
* Complex numbers (`(x,y)`), tagged objects, binary integers, and unit
  objects are not implemented.

Entry rule: `program`
