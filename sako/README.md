# SAKO Grammar

SAKO ("System Automatycznego KOdowania" - "Automatic Coding System") is a
1959-60 Polish numerical-computation programming language designed by a team
at the ZAM (Zakład Aparatów Matematycznych) division of the Polish Academy
of Sciences. It was originally built for the XYZ and ZAM-2 computers and
later ported to ZAM-21, ZAM-41, and Mińsk-22. Programs read like a short
sequence of arithmetic assignments, conditional/unconditional jumps, and
I/O commands, framed by a fixed "czołówka" (header) and ended by `KONIEC`.
All keywords are Polish words.

## Source

[Instytut Maszyn Matematycznych](https://pl.wikipedia.org/wiki/Instytut_Maszyn_Matematycznych)
(Polish Academy of Sciences' Institute of Mathematical Machines), the
institute that designed SAKO and the ZAM computer family it targeted.

## Specification

Szmelter, J. and Bal-Ińska, K., *"Język programowania SAKO dla ZAM-41:
Opis"* (Warszawa, 1971, Instytut Maszyn Matematycznych):
<https://delibra.bg.polsl.pl/Content/23361/Jezyk_oprogramowania_SAKO.pdf>
(publication page:
<https://delibra.bg.polsl.pl/dlibra/publication/23361>). The manual is in
Polish.

## Notes

This grammar was built from the manual above, section by section (§1-§32),
including its final "Zestawienie omówionych rozkazów języka SAKO" (§30,
summary of all discussed commands). A local copy of the PDF is saved at
`docs/szmelter-balinska-1971-sako.pdf` since it is a scanned document on an
institutional library site whose links are liable to move; it carries a
real, if OCR-noisy, embedded Polish text layer.

Scope and known limitations:

- The language's handful of short keywords (`Z`, `NA`, `DO`, `OD`, `TAK`,
  among the longer ones) are reserved words of this grammar. A real SAKO
  variable could coincide with one of these (e.g. a one-letter variable
  named `Z`); the example programs in `examples/` deliberately avoid using
  any reserved word as a variable name, but the grammar itself cannot
  distinguish "the keyword `Z`" from "the variable `Z`" since both would be
  the same token.
- The exponentiation operator mentioned in passing in §5 ("potęgowanie")
  could not be confirmed from the OCR'd text with a specific, unambiguous
  symbol (the scanned table in §30 renders the symbol as a corrupted
  glyph), so this grammar does not implement a dedicated power operator.
  The four confirmed arithmetic operators - `+`, `-`, `$` (multiply, *not*
  `*`), and `/` (divide) - are implemented, along with the standard
  functions shown in the examples (`PWK` for square root, `SIN`, `COS`,
  `TG`, `EXP`, etc., all handled generically as ordinary function calls).
- `GDY` (conditional-jump) comparisons support only `]` for "greater than"
  and `=` for "equals", matching the manual's explicit statement that `]`
  is the *only* inequality sign the language allows (there is no `<`/`[`
  form).
- Variable/block/structure declarations (`CAŁKOWITE`, `BLOK`, `STRUKTURA`)
  and subprogram definitions (`PODPROGRAM`/`WROC`, including the partial
  argument-binding form `PODSTAW`) are parsed structurally but their
  memory-reservation and argument-passing *semantics* (by name for blocks,
  by value for plain variables, etc.) are not enforced - this grammar is a
  syntax recognizer, not a SAKO interpreter.
- `TEKST :` followed by a literal output line is lexed as a single token
  (keyword + colon + the entire following line) rather than through a
  lexer-mode switch, since that keeps the literal line's text - which can
  contain other keywords, letters, spaces and `=` signs - from being
  re-tokenized against the rest of the keyword list.

Entry rule: `program`
