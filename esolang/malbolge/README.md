# Malbolge Grammar

[Malbolge](https://esolangs.org/wiki/Malbolge) is an esoteric programming
language invented by Ben Olmstead in 1998 and named after Malebolge, the
eighth circle of Hell in Dante's Inferno. It was deliberately designed to be
almost impossible to program in, through a ternary (base-3) virtual machine
with self-modifying code, a "crazy operation" in place of ordinary
arithmetic, and instructions whose meaning depends on where they sit in the
program rather than on the character alone. Its notoriety is well earned: the
first "Hello, World!" program was produced about two years after the
language's release, by an automated search program rather than by a human,
and a working "99 Bottles of Beer" program was not published until 2005. See
also [Wikipedia](https://en.wikipedia.org/wiki/Malbolge).

## Source

https://esolangs.org/wiki/Malbolge

## Specification

* https://esolangs.org/wiki/Malbolge
* https://en.wikipedia.org/wiki/Malbolge

## Notes

A Malbolge program is, syntactically, a flat stream of printable-ASCII
"instruction" characters (codes 33-126, i.e. `!` through `~`). This grammar
models exactly that: `INSTR` matches any character in that range, and
`program` is a (possibly empty) sequence of `INSTR` tokens terminated by
`EOF`. Whitespace -- spaces, tabs, and line breaks -- between instruction
characters is skipped, matching every real Malbolge implementation, which
loads only the non-whitespace, in-range bytes of the source into memory and
ignores everything else; programs may therefore be written on one line or
split across several.

This grammar deliberately does **not** encode Malbolge's famous
position-dependent "trit" instruction decoding, in which the actual opcode a
given source character denotes is `(ascii_code_of_char + position_index) mod
94`, mapped through a fixed 94-entry table onto one of 8 real opcodes.
Whether a given character is a `i`, `<`, `/`, `*`, `j`, `p`, `o`, or `v`
(etc.) instruction is a property of *where* that character falls in the
token stream, not something resolvable by a context-free grammar at
parse time -- it is squarely a runtime/semantic concern for a Malbolge
interpreter, not a parse-time syntax concern, and is out of scope for this
grammar. Every printable-ASCII character is syntactically valid at every
position; a context-free grammar has no way to reject a character for being
the "wrong" instruction at a given index, since that validity is computed
from self-modifying machine state during execution, not from the grammar of
the source text.

The `examples/` directory includes two programs transcribed verbatim from
published sources: a "Hello, World!" program (`hello_world.mb`, attributed to
Kamila Szewczyk, as given on the Wikipedia article) and the canonical `cat`
program from both the Esolang and Wikipedia articles (`cat.mb`), along with
its "normalized Malbolge" translation (`cat_normalized.mb`). The rest are
synthetic inputs exercising different parts of the printable-ASCII range and
different whitespace arrangements (inline tabs, blank lines, leading and
trailing whitespace, single- vs. multi-line layout).

Entry rule: `program`
