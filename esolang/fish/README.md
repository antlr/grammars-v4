# Fish (><>) Grammar

[Fish](https://esolangs.org/wiki/Fish) (`><>`, pronounced "fish") is a
two-dimensional, stack-based esoteric programming language in the Befunge
family. Program source is laid out as a grid of single-character
instructions; an instruction pointer moves across the grid in one of the
four cardinal directions, changing direction when it hits a mirror (`/`,
`\`, `_`, `|`, `#`) or a direction instruction (`>`, `<`, `^`, `v`), and
wrapping around when it runs off an edge of the grid. `><>` itself is one
of the direction-change idioms that gives the language its name.

## Source

https://esolangs.org/wiki/Fish

## Specification

https://esolangs.org/wiki/Fish

The esolangs wiki article is the only authoritative, maintained reference
for `><>`; there is no separate formal language specification document or
standards-body reference, and the language has no Wikipedia article.

## Notes

This grammar models only the lexical/structural syntax of Fish source
text: a grid of instruction characters, organized into rows separated by
`[\r\n]+`. It does not model Fish's runtime semantics — the operand
stack(s), the instruction pointer or its direction, the register, mirror
reflection logic, or the effect of `g`/`p` on the grid at runtime. Every
instruction character documented on the esolangs wiki page is recognized
as a lexical token: movement (`>` `<` `^` `v`), mirrors and random
direction (`/` `\` `_` `|` `#` `x`), flow control (`!` `?` `.` `;`),
hexadecimal digit literals (`0`-`9`, `a`-`f`), arithmetic and comparison
(`+` `-` `*` `,` `%` `=` `)` `(`), stack manipulation (`:` `~` `$` `@` `}`
`{` `r` `l` `[` `]`), I/O (`o` `n` `i`), the register (`&`), grid get/put
(`g` `p`), and the `t` ("timewarp"/execution-delay) instruction.

The one piece of real lexical structure in Fish — besides the 2D grid
layout itself — is string mode: `'` and `"` each toggle a mode in which
every character up to the matching quote is pushed as a character-code
literal rather than being interpreted as an instruction. This grammar
models that with dedicated lexer modes (`SQ_STRING` for `'...'` and
`DQ_STRING` for `"..."`), so an instruction character such as `>` or `;`
appearing inside a string literal is lexed as string content, not as an
instruction. A single space outside of string mode is treated as a NOP
and skipped, matching the language's own treatment of blank grid cells;
grid column position is not otherwise tracked, since this grammar does
not model execution.

Entry rule: `program`
