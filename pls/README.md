# PL/S Grammar

[PL/S](https://en.wikipedia.org/wiki/PL/S) (Programming Language/Systems) is
IBM's proprietary systems-programming dialect of PL/I, developed internally
in the late 1960s (originally as "Basic Systems Language") and used to
implement much of OS/360 and later MVS and other IBM systems software. It
strips out PL/I's high-level I/O and library features in favor of low-level
systems constructs, while keeping most of PL/I's declaration, expression,
and control-flow syntax. It was succeeded internally by PL/S II, PL/S III,
PL/AS, and later PL/X.

## Source

IBM. See also this repository's existing
[`pl1/ibm-os-pli`](../pl1/ibm-os-pli) grammar, whose declaration/attribute,
expression, and control-flow conventions this grammar reuses heavily for the
syntax PL/S shares with standard OS PL/I.

## Specification

IBM, *PL/S II Programming Guide*, GC28-6794-0 (May 1974), scanned and hosted
on [bitsavers.org](https://www.bitsavers.org/pdf/ibm/360/pls/GC28-6794-0_PLSIIguideMay74.pdf).

For the PL/I-family core this grammar reuses, see also IBM's current
[Enterprise PL/I for z/OS documentation
library](https://www.ibm.com/support/pages/enterprise-pli-zos-documentation-library).

## Notes

**The GC28-6794-0 manual above could not actually be fetched or read in this
session.** This repo's sandbox blocked every automated download attempt:
bitsavers.org itself returns an HTTP 403 (anti-bot protection) to
unauthenticated automated requests, and the known bitsavers mirrors
(`ftp.mirrorservice.org`, `kuiper.mirrorservice.org`) were refused outright
by the sandbox's own network policy before a request could even be sent. No
PDF could therefore be downloaded, so there is **no local copy under
`docs/`** for this grammar (unlike this campaign's usual practice) — that is
a known gap against the usual checklist, left for a maintainer with
unrestricted network access to fill in. The link above is the correct,
stable catalog location (confirmed via web search and the Computer History
Museum's catalog record for GC28-6794) and is expected to resolve in an
ordinary browser; it was not independently verified to return 200 from this
session.

Because the primary manual could not be read, this grammar was built from
secondary sourcing instead: the Wikipedia PL/S article, general secondary
literature on PL/S/PL/S II/PL/X, and this repository's own
`pl1/ibm-os-pli` grammar for the PL/I-family core. Per that sourcing, this
grammar documents what is genuinely different from (or restricted relative
to) standard OS PL/I, rather than inventing differences:

- **No I/O statements.** PL/S has no `GET`/`PUT`/`READ`/`WRITE`/`OPEN`/
  `CLOSE`, no `FORMAT`, and no stream- or record-I/O data specifications of
  any kind — this is PL/S's best-documented and most consistently-cited
  difference from standard PL/I, and this grammar omits all such statements
  entirely rather than modeling a restricted version of them.
- **`BASED`, `POINTER`, bit-string (`BIT`), and `DEFINED` (storage overlay)
  declarations are present and heavily used** — these are shared with
  standard PL/I rather than being PL/S-specific, but they are PL/S's
  primary tools for systems-level pointer/storage manipulation (based
  variables addressed by `ADDR`, bit masks combined with `&`/`|`/`^`), so
  the grammar gives them first-class, prominent support.
  `pls/examples/02_based_pointer.pls`, `03_bit_string.pls`, and
  `04_based_structure_array.pls` exercise these.
- **Inline assembler block (`assemblerStatement` in `Pls.g4`) and register
  references (`R0`-`R15` as plain identifiers in operand position) are a
  conservative, explicitly-approximate addition.** Secondary sources
  (including the Wikipedia PL/S article) state that PL/S supports inline
  assembly and explicit control over register usage, which is exactly the
  kind of systems-programming-specific capability the task asked this
  grammar to capture — but none of those sources give the actual IBM
  syntax, and the one manual that would (GC28-6794-0) could not be read
  (see above). Rather than silently omitting a documented capability, or
  inventing exact IBM syntax with no way to check it, the grammar models it
  as a generic `ASSEMBLER; <mnemonic operand,operand...;>* END;` block
  (`pls/examples/09_assembler_block.pls`) — syntactically plausible and
  internally consistent, but **not verified against the real IBM syntax**.
  A maintainer with access to the manual should replace this rule with the
  documented form.
- **Preprocessor (`%INCLUDE`, `%IF`/`%THEN`/`%ELSE`)** is carried over from
  the PL/I family largely unchanged, since conditional compilation and
  macro-like source inclusion is standard practice in PL/I-descended systems
  code and is reflected in `pl1/ibm-os-pli`'s own preprocessor rules.
- Everything else — `PROC`/`END` procedure blocks, `DECLARE`/`DCL`,
  `IF`/`THEN`/`ELSE`, `DO` (plain, `WHILE`, `UNTIL`, iterative `TO`/`BY`),
  `SELECT`/`WHEN`/`OTHERWISE`, `GOTO`/`GO TO`, `CALL`, `RETURN`, built-in
  functions (`SUBSTR`, `LENGTH`, `ADDR`, `BOOL`, `UNSPEC`, `SHR`/`SHL`,
  `HBOUND`/`LBOUND`, `NULL`), and literal forms (`'...'B` bit strings,
  `'...'X` hex strings, decimal/float constants, quoted character strings)
  — is standard PL/I-family surface syntax, reused from
  `pl1/ibm-os-pli`'s conventions.

Honest bottom line per the task's own framing: **this is substantially a
restricted PL/I subset** (no I/O) **plus one documented-but-unverified
systems extension** (inline assembly/register control), which matches what
the secondary sources say about PL/S — not a wholesale reinvention of PL/I
syntax.

Identifiers follow PL/I convention (`[a-zA-Z$#@][a-zA-Z$#@0-9]*`); keywords
are matched as literal uppercase tokens (matching the convention of all
examples and of `pl1/ibm-os-pli`). The lexer's `WS` rule skips all of
`[ \t\r\n]+` so CRLF/LF source is handled uniformly; PL/S, like PL/I, is
free-form and statement-terminated by `;`, so there is no separate
significant-EOL token.

Entry rule: `program`
