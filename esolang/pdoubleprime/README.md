# P′′ Grammar

[P′′](https://en.wikipedia.org/wiki/P%E2%80%B2%E2%80%B2) (P double-prime) is a minimal
programming language that Corrado Böhm introduced in 1964, in his paper "Macchine
calcolatrici ed automi" ("On a family of Turing machines and the related programming
language"), to give a constructive proof that a small, restricted instruction set is
Turing-complete. It directly inspired the 1966 Böhm–Jacopini structured-program
theorem and, much later, the esoteric language [Brainfuck](https://en.wikipedia.org/wiki/Brainfuck)
(see `esolang/brainfuck/` in this repository), which is essentially P′′ with its
symbols mirrored and renamed.

## Source

* [Esolang wiki: Prehistory of esoteric programming languages](https://esolangs.org/wiki/Prehistory_of_esoteric_programming_languages)

## Specification

* [Wikipedia: P′′](https://en.wikipedia.org/wiki/P%E2%80%B2%E2%80%B2)

## Notes

Böhm's original 1964 definition of P′′ is a 4-symbol language with no I/O: programs
are words over `R` (move the tape head right), `λ` (increment the current cell, then
move the head left — one indivisible instruction, not two), `(`, and `)` (loop while
the current cell is nonzero). That terse, combined-symbol form is trivial to parse
(one rule, four tokens) and isn't very interesting as an ANTLR grammar.

This grammar instead targets the **practical/separated variant** of P′′ documented on
the Esolang wiki (sourced there from James McCaffrey's blog), which splits movement
from incrementing and adds I/O so that programs are actually runnable, while staying
in the spirit of Böhm's original instruction set. Concretely, this grammar recognizes
ASCII instruction characters (deliberately avoiding the literal Unicode `λ` used in
the formal definition):

| Symbol | Meaning                              | Corresponds to          |
|--------|---------------------------------------|--------------------------|
| `>`    | move the head right                   | Böhm's `R`                |
| `<`    | move the head left                    | (the "move left" half of Böhm's `λ`, split out) |
| `+`    | increment the current cell            | (the "increment" half of Böhm's `λ`, split out) |
| `-`    | decrement the current cell            | not in the 1964 formal language; added for a practical, runnable variant |
| `[`    | begin loop while current cell nonzero | Böhm's `(`                |
| `]`    | end loop                              | Böhm's `)`                |
| `.`    | output the current cell               | not in the 1964 formal language; added for I/O |
| `,`    | input into the current cell           | not in the 1964 formal language; added for I/O |

Because this grammar and `esolang/brainfuck/`'s grammar in this repository describe
nearly isomorphic languages — P′′ is brainfuck's direct formal ancestor — the two
`.g4` files are structurally very similar by necessity. This file was written
independently to the specification above, not copied or aliased from brainfuck's
grammar; the similarity reflects how close the two languages genuinely are, not
duplication.

Any character that is not one of the eight instruction symbols above (whitespace,
newlines, or any other text) is treated as a comment and ignored, following the same
convention brainfuck uses.

Entry rule: `file_`
