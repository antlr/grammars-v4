# ArnoldC Grammar

[ArnoldC](https://esolangs.org/wiki/ArnoldC) is an esoteric programming
language whose keywords are quotes from Arnold Schwarzenegger movies. Program
and method boundaries, variable declaration, assignment, arithmetic,
comparisons, boolean logic, `if`/`else`, `while` loops, printing, reading
input, and method calls are each spelled out as a fixed, all-caps movie-quote
phrase rather than a symbol or short keyword (e.g. `IT'S SHOWTIME` to start a
program, `GET TO THE CHOPPER` ... `ENOUGH TALK` to assign a variable).

## Source

* [lhartikk/ArnoldC on GitHub](https://github.com/lhartikk/ArnoldC) — the
  reference implementation (a Scala/Parboiled interpreter and compiler).

## Specification

* [ArnoldC on esolangs.org](https://esolangs.org/wiki/ArnoldC)
* [ArnoldC wiki (complete instructions) on GitHub](https://github.com/lhartikk/ArnoldC/wiki/ArnoldC)

## Notes

This grammar models the statement and keyword vocabulary documented on the
esolangs.org wiki page and confirmed against the reference parser
(`ArnoldParser.scala`) in the GitHub repository, including phrases not called
out on the wiki (`I LET HIM GO` for modulo, `I WANT TO ASK YOU A BUNCH OF
QUESTIONS AND I WANT TO HAVE THEM ANSWERED IMMEDIATELY` for reading input, and
`GET YOUR ASS TO MARS` for assigning a method call's result to a variable).

Known scope limitations:

* The reference language has no `NOT`, less-than, or not-equal operator;
  only `YOU ARE NOT YOU YOU ARE ME` (equal) and `LET OFF SOME STEAM BENNET`
  (greater-than) are available, and this grammar does not invent additional
  comparison phrases beyond those.
* `if`/`while` conditions and chained arithmetic/boolean expressions are
  modeled as an operand optionally followed by further `(operator operand)`
  pairs, mirroring how the reference implementation expects conditions to be
  pre-computed into a single operand rather than supporting general infix
  expression syntax with parentheses.
* End-of-line handling is simplified relative to the reference parser: this
  grammar treats newlines (`[\r\n]+`) purely as insignificant whitespace
  rather than as a statement separator that the reference implementation's
  own grammar is sensitive to, since the fixed-phrase keywords already make
  statement boundaries unambiguous for parsing purposes.

Entry rule: `program`
