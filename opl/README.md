# OPL Grammar

[OPL](https://en.wikipedia.org/wiki/Open_Programming_Language) (Organiser
Programming Language) is Psion's built-in, BASIC-like programming language
for its range of handheld computers — from the original Psion Organiser
through the Organiser II, the Series 3/3a/3c, the Siena, and the EPOC32-based
Series 5/5mx. Programs ("modules") are made up of named `PROC`/`ENDP`
procedures containing statements executed one by one, with `LOCAL`/`GLOBAL`
variable declarations, `IF`/`WHILE`/`DO` control structures, and keywords for
screen output, keyboard input and simple data-file handling.

## Source

[Psion PLC](https://en.wikipedia.org/wiki/Psion_(company)) (now part of
[Panasonic](https://en.wikipedia.org/wiki/Panasonic)), the original publisher
of OPL and its handheld computers.

## Specification

This grammar targets the **Psion Series 3/3a dialect of OPL** (`PROC`/`ENDP`
procedures, `LOCAL`/`GLOBAL` with `%`/`&`/`$` type suffixes, `IF`/`ELSEIF`/
`ELSE`/`ENDIF`, `WHILE`/`ENDWH`, `DO`/`UNTIL`, labels/`GOTO`, `VECTOR`/`ENDV`,
`PRINT`/`GET`/`INPUT`, `REM` comments), checked against the "PSION Programming
Reference" mirror hosted at the University of Siegen:

- [PSION Programming Reference — index](https://www.unix-ag.uni-siegen.de/docs/psionopl/psion.htm)
- [Chapter 1 — Creating and running programs](https://www.unix-ag.uni-siegen.de/docs/psionopl/b01creat.htm) (`PROC`/`ENDP`)
- [Chapter 2 — Variables and constants](https://www.unix-ag.uni-siegen.de/docs/psionopl/b02var.htm) (`LOCAL`/`GLOBAL`, type suffixes, `PRINT`, `INPUT`, `REM`)
- [Chapter 3 — Loops and branches](https://www.unix-ag.uni-siegen.de/docs/psionopl/b03loop.htm) (`DO`/`UNTIL`, `WHILE`/`ENDWH`, `IF`/`ELSEIF`/`ELSE`/`ENDIF`, `GOTO`, `VECTOR`/`ENDV`, `BREAK`/`CONTINUE`/`STOP`)
- [Chapter 4 — Calling procedures](https://www.unix-ag.uni-siegen.de/docs/psionopl/b04call.htm) (parameters, `RETURN`, `GLOBAL`)
- [Chapter 13 — Alphabetic listing](https://www.unix-ag.uni-siegen.de/docs/psionopl/b13alpha.htm) (full keyword reference)

Also consulted, for the earlier Organiser II (LZ/LZ64) dialect this grammar
does **not** target (it has no `PROC`/`ENDP` — procedures are delimited only
by a colon-terminated name and the next procedure or a `RETURN`):

- [Jaap's Psion II page — LZ/LZ64 Programming Manual](https://www.jaapsch.net/psion/manlzpg.htm)
- [retroisle.com — LZ/LZ64 Programming Manual](https://retroisle.com/others/psion/organiser2/OriginalDocs/lzprogmanual.php)

All of the above were fetched and confirmed to resolve while writing this
grammar. Local copies of the HTML chapters actually used are saved under
`opl/docs/` per this repository's convention. The
`https://psion.tornadodesign.co.uk/Psion/Psion%20Documents/OPL%20User%20Guide.pdf`
link suggested as a possible Series 5 source returns HTTP 404 and was not
used.

## Notes

**No native `FOR`/`NEXT` loop.** Every OPL reference checked for this
grammar — the Series 3/3a "PSION Programming Reference" above, the
Organiser II LZ/LZ64 manual, the EPOC Release 5 OPL keyword reference
(`mheinz.home.ktk.de/opl/ref/f.html`), and the *Programming Psion Computers*
book (covering SIBO and Series 5) — document only `WHILE`/`ENDWH` and
`DO`/`UNTIL` as looping structures. `NEXT` exists only as an unrelated
data-file command (it positions to the next record in an open file) and
`FOR` is not an OPL keyword at all in any of these sources. This grammar
nonetheless includes a `FOR <var>=<expr> TO <expr> (STEP <expr>)? ... NEXT`
loop as a deliberate, clearly-marked extension beyond the verified
specification, since the task that produced this grammar called for it;
`opl/examples/for_next.opl` is the only example that relies on it, and it
should not be taken as evidence of real Series 3/3a or Series 5 OPL syntax.

**Scope.** This grammar covers the structured-programming core of OPL:
procedures and parameters, declarations, expressions and the arithmetic/
relational/logical operators, the control structures above, `GOTO`/labels,
`VECTOR`/`ENDV`, and the console I/O keywords (`PRINT`, `INPUT`, `GET`,
`GET$`, `KEY`, `KEY$`, `AT`, `PAUSE`, `CLS`). It does not attempt the much
larger surface of data-file (`OPEN`/`CREATE`/`FIND`/...), graphics (`g...`),
menu/dialog (`m...`/`d...`), or OPX-library keywords documented in the later
chapters of the reference above — those are a natural follow-up but are out
of scope here.

**The `%` percent-of operator.** The reference describes `%` doubling as a
binary "percent of" operator (e.g. `p1+p2 %` meaning "p1 plus p2 percent of
p1") in addition to the `%X` character-code form (e.g. `%Z` for the code of
`Z`) and the integer-variable type suffix. This grammar treats a standalone
`%` as an ordinary binary operator at the same precedence as `*`/`/`, and
`%` immediately followed by a name or digit as a character-code literal; the
exact semantics of the single-operand form shown in the reference are not
modelled.

Entry rule: `module`
