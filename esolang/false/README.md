# FALSE Grammar

[FALSE](https://esolangs.org/wiki/FALSE) is a minimal, stack-based esoteric
programming language designed by Wouter van Oortmerssen in 1993. It was
created to demonstrate that a useful compiler could be written in under 1024
bytes, and its terse, single-character operators later inspired languages
such as Brainfuck and Befunge.

## Source

* [FALSE on Esolang wiki](https://esolangs.org/wiki/FALSE)
* [strlen.com FALSE language page](https://strlen.com/false-language/)

## Specification

* [Original FALSE language specification (Wouter van Oortmerssen)](https://strlen.com/files/lang/false/false.txt)
* [Esolang wiki page](https://esolangs.org/wiki/FALSE) (used to cross-check the
  command set, since the original specification file is plain ASCII text
  that does not render the two non-ASCII command characters cleanly in every
  viewer)

## Notes

This grammar covers only the lexical and syntactic structure of FALSE
programs: integer and character literals, single-letter variables (`a`-`z`),
`[...]` lambda/code blocks, `"..."` string literals, `{...}` comments, and
the full set of single-character stack, arithmetic, comparison, logical,
I/O, and control-flow command tokens (`+ - * / _ = > & | ~ $ % \ @ ø ? # : ;
! . , ^ ß`), plus the `` ` `` inline-assembly word emitter from the original
Amiga implementation. It does not implement any runtime semantics (stack
effects, variable storage, I/O behavior, or the inline-assembler encoding) —
those are left to an interpreter or compiler built on top of the parse tree.

The `pick` and `flush` commands are written in the original specification as
two 8-bit characters that most terminals and editors cannot type directly
(their Amiga keyboard shortcuts are noted as alt-o and alt-s). Following the
Esolang wiki's transcription, this grammar uses `ø` (U+00F8, LATIN SMALL
LETTER O WITH STROKE) for `pick` and `ß` (U+00DF, LATIN SMALL LETTER SHARP
S) for `flush`.

Comments (`{ ... }`) are not nested, matching the original specification.
Whitespace (including newlines) is otherwise insignificant except where it
is needed to separate consecutive integer literals.

Entry rule: `program`
