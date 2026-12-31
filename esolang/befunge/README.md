# Befunge-93 Grammar

[Befunge](https://en.wikipedia.org/wiki/Befunge) is an esoteric, stack-based
programming language whose source code is laid out as a two-dimensional grid
of single-character instructions; the instruction pointer can move up, down,
left, or right (and change direction mid-program), which lets the program's
control flow be a literal shape on the page. This grammar covers
[Befunge-93](https://esolangs.org/wiki/Befunge), the original, fixed-size
(80x25), unextended dialect.

## Source

https://esolangs.org/wiki/Befunge

## Specification

The canonical Befunge-93 reference is Chris Pressey's original specification,
mirrored in the Catseye Software `Befunge-93` repository:
https://github.com/catseye/Befunge-93/blob/master/doc/Befunge-93.markdown

## Notes

This grammar models only the lexical/structural syntax of Befunge-93 source
text: a grid of instruction characters, organized into rows separated by
`[\r\n]+`. It does not model Befunge's runtime semantics (the operand stack,
the instruction pointer, its direction, or `"` string mode's effect on
lexing) — every character in the grid, including letters that would only be
meaningful inside a string-mode literal at runtime, is accepted as a `cell`
by this grammar. This mirrors the real language: any byte is valid Befunge-93
source, since whether a given character is "code" or "data" depends on
control flow at runtime, not on static syntax. There is no comment syntax in
Befunge-93; unused grid cells are conventionally filled with spaces, which
this grammar also treats as an ordinary cell.

Entry rule: `program`
