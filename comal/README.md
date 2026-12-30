# COMAL Grammar

[COMAL](https://en.wikipedia.org/wiki/COMAL) (Common Algorithmic Language) is
a structured, Pascal-influenced BASIC dialect created in 1973 by Børge R.
Christensen and Benedict Løfstedt in Denmark, for teaching structured
programming to schoolchildren. It became popular across Scandinavian and
other European schools through the 1980s, running on home computers such as
the Commodore 64 and BBC Micro as well as dedicated COMAL workstations.

This grammar targets **COMAL-80**, the "Common Core" dialect agreed by
European COMAL implementers around 1980 and subsequently the de facto
standard implemented by most COMAL interpreters. Unlike `basic/` in this
repository, which covers line-number-driven classic/Full BASIC dialects
where control flow is expressed with `GOTO`/`GOSUB` to numbered lines, COMAL
is block-structured: loops and conditionals are delimited by their own
keyword pairs (`WHILE`/`ENDWHILE`, `REPEAT`/`UNTIL`, `IF`/`THEN`/`ELSE`/
`ENDIF`, `FOR`/`NEXT`, `CASE`/`WHEN`/`OTHERWISE`/`ENDCASE`) and procedures
are named, nested blocks (`PROC`/`ENDPROC`, `FUNC`/`ENDFUNC`) rather than
`GOSUB` targets. Leading line numbers are still accepted by this grammar
(many COMAL editors auto-numbered lines), but they play no role in the
grammar's block structure.

## Source

[datamuseum.dk COMAL / COMAL-80 standardization history](https://datamuseum.dk/wiki/COMAL/standardization)

## Specification

[COMAL 80 Definition (25 March 1980 working-group proposal for the COMAL-80
nucleus)](https://datamuseum.dk/bits/30003757) — the proposal document that
defined the COMAL-80 "Common Core" targeted by this grammar. A later,
more detailed formal syntax/semantics document, Kevin Ryan's "COMAL Kernel —
Syntax & Semantics" (April 1985), is also archived at
[datamuseum.dk](https://datamuseum.dk/bits/30008197) and was used as a
cross-check for keyword and block-structure details.

## Notes

This grammar covers COMAL-80's structured control-flow core: `PROC`/
`ENDPROC` and `FUNC`/`ENDFUNC` definitions (with `REF` parameters, `LOCAL`
declarations and `CLOSED` functions), `WHILE`/`ENDWHILE`, `REPEAT`/`UNTIL`,
`IF`/`THEN`/`ELSE`/`ELIF`/`ENDIF` (both the block form and a single-line
short `IF ... THEN stmt [ELSE stmt]` form), `FOR`/`TO`/`STEP`/`NEXT`,
`CASE`/`OF`/`WHEN`/`OTHERWISE`/`ENDCASE`, `PRINT`/`INPUT`, `DIM`-declared
arrays (including string arrays using the traditional `$` suffix), and the
standard arithmetic/relational/logical operators.

Scope limitations, to keep the grammar focused on the language core rather
than implementation-specific extensions:

* Graphics, file I/O (`OPEN`/`CLOSE`/`RANDOM` records), and turtle-graphics
  extensions found in some COMAL implementations (e.g. Commodore COMAL-80's
  `DRAW`, `GET`) are out of scope — unlike `basic/fullbasic`, which does
  model that ANSI Full BASIC file/graphics surface, this grammar covers only
  COMAL's structured-programming core.
* Multiple statements per physical line (some implementations allow a
  statement separator on one line) are not modeled; each statement occupies
  its own line, which matches the style COMAL programs are conventionally
  written and auto-formatted in.
* String concatenation uses `&`, matching common COMAL-80 implementations;
  implementation-specific string functions (`LEN`, `MID$`, etc.) are not
  modeled as builtins — they parse as ordinary function calls via the
  grammar's generic `funcCall` rule.

Entry rule: `program`
