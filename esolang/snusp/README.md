# SNUSP Grammar

[SNUSP](https://esolangs.org/wiki/SNUSP) is a two-dimensional esoteric
programming language invented by Daniel Brockman around September 2003. It is
"essentially Brainfuck with two-dimensional control flow": the Brainfuck-like
memory/IO instructions (`>` `<` `+` `-` `,` `.`) sit on a 2D grid, where mirror
characters (`\` `/`) redirect the instruction pointer's direction, `!`/`?`
skip the next instruction unconditionally/on a zero cell, and (in the Modular
dialect) `@`/`#` push/pop a call stack to support subroutines. Any character
that is not one of these instructions is a NOOP (comment/filler), which is
how labels, blank filler, and ASCII-art flow markers (`=`, `|`) appear in
published SNUSP programs, including the grid layout in the Notes section
below.

## Source

https://esolangs.org/wiki/SNUSP

## Specification

https://esolangs.org/wiki/SNUSP

There is no separate, finished canonical specification site. The esolangs.org
wiki page states that a working draft specification (version 1.0) was
started but never finished, and that page is the primary, de facto reference
for the language's syntax and semantics. The wiki page's "External resources"
section links to a draft spec/example code archive
(https://github.com/graue/esofiles/tree/master/snusp/) and several
third-party interpreters, but none of those supersede the wiki page as the
authoritative description of the instruction set used by this grammar.

## Notes

This grammar is purely structural/lexical: it recognizes the SNUSP grid
(lines of instruction and NOOP characters) and tokenizes every recognized
instruction character, but it does not model instruction-pointer movement,
mirror reflection, call-stack semantics, or any other runtime behavior.

Scope covers:

* Core SNUSP: `>` `<` `+` `-` `,` `.` (Brainfuck-equivalent memory/IO ops),
  `\` `/` (mirrors), `!` (unconditional skip), `?` (skip if current cell is
  zero), and `$` (marks the IP's initial grid position; if absent, execution
  starts at the top-left character).
* Modular SNUSP: `@` (ENTER: push IP/direction onto the call stack) and `#`
  (LEAVE: pop the call stack, or end the program/thread if the stack is
  empty).

Out of scope: Bloated SNUSP's extensions — 2D data space (`:` UP, `;` DOWN),
threading (`&` SPLIT), and randomization (`%` RAND) — are not recognized as
instructions by this grammar; any of those characters appearing in an example
would simply be treated as a NOOP, same as any other non-instruction
character (e.g. letters used as comments/labels, or `=`/`|` used as ASCII-art
flow markers).

`examples/hello_world.snusp` is transcribed from the Hello World example on
the esolangs.org wiki page (Modular SNUSP, using `@`/`#`).

Entry rule: `program`
