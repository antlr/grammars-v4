# Whitespace Grammar

[Whitespace](https://esolangs.org/wiki/Whitespace) is an esoteric programming
language in which only whitespace characters (space, tab, and linefeed) are
significant to the interpreter; every other character is treated as a comment
and is ignored. This makes a Whitespace program's "visible" text free for
arbitrary human-readable commentary, while the actual program is encoded in
the otherwise invisible whitespace.

## Source

[Whitespace on the Esolang wiki](https://esolangs.org/wiki/Whitespace)

## Specification

[Whitespace language overview and instruction set (Esolang wiki)](https://esolangs.org/wiki/Whitespace)

The wiki page documents the five instruction modification parameter (IMP)
families used by this grammar: Stack Manipulation (`[Space]`), Arithmetic
(`[Tab][Space]`), Heap Access (`[Tab][Tab]`), Flow Control (`[LF]`), and I/O
(`[Tab][LF]`), along with the number/label encoding (a sign bit followed by
binary digit bits, terminated by a linefeed).

## Notes

* This grammar models only the lexical/structural token sequence of
  Whitespace programs (the IMP + command token sequences, and the
  sign/bit/terminator encoding of numbers and labels). It does not model any
  runtime semantics (stack, heap, jumps, I/O behavior).
* Per the specification, any character other than space, tab, or linefeed is
  a comment and is skipped by the lexer (`COMMENT : . -> skip ;`). This lets
  plain-text commentary be interleaved with the significant whitespace
  tokens, which is the common convention for writing readable Whitespace
  source (see `examples/helloworld_commented.ws`).
* The `copy` (copy nth item) and `slide` stack instructions are later
  additions to the original Whitespace specification; they are included
  here since they are part of the commonly implemented instruction set.

Entry rule: `program`
