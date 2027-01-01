# STEP-M Grammar

STEP-M is a low-level, accumulator/bit-logic instruction-list programming
language for [Siemens TELEPERM M](https://de.wikipedia.org/wiki/Teleperm), an
industrial automation system used widely in process control including power
plant instrumentation and control. (TELEPERM doesn't have an English
Wikipedia article; the German one is linked instead.) TELEPERM M's nuclear-specific sibling
platforms (TELEPERM-ME, later TELEPERM XS) were used in nuclear power plant
instrumentation and control systems. STEP-M is used alongside the separate,
higher-level TML language to write custom STEP-type function blocks when the
system's standard function-block library isn't enough.

## Source

Siemens Industry Online Support — Siemens continues to publish TELEPERM M
documentation for customers free of charge through its support portal, at
<https://cache.industry.siemens.com/dl/files/262/18317262/att_64345/v1/C79000-G8000-C416_02_Bd3.pdf>
(the support-portal page this was originally found through,
`support.industry.siemens.com`, blocks simple automated fetches with bot
protection even though it's freely browsable; this CDN URL it redirects to
does not).

## Specification

Siemens, *TELEPERM M Automatisierungssystem AS 235 — Systemsoftware,
Beschreibung* (order no. C79000-T8000-C416-02, edition A2, (c) Siemens AG
1992), fetched from the URL above. A local copy is saved at
`docs/C79000-T8000-C416-A2_Teleperm-M-Systemsoftware-AS235.pdf`. Section
10.7.5, "STEP-M-Anweisungsumfang (tabellarische Auflistung)" ("STEP-M
instruction set, tabular listing"), and 10.7.6 are this grammar's primary
source — a real, detailed instruction table, not a secondary description.

## Notes

- **This is a real, legitimately-sourced industrial automation language**,
  unlike the nuclear-specific SKALA computer researched in the same session as
  this grammar (see `skala-sim/` in this repo) — the real SKALA software was
  never published anywhere, but Siemens does freely publish TELEPERM M's
  documentation, including this detailed STEP-M instruction table. (The actual
  IEC 61131-3 industrial-automation standard, by contrast, is a copyrighted,
  commercially-sold document and was deliberately not pursued as a source for
  any grammar in this repo.)
- **Scope:** this grammar covers STEP-M's own instruction set only — block
  definition (`D,STEP,name;` / `D,STEP,name:nr;` ... `DE;`), hardware I/O
  logic (`UE`/`OE`/`UNE`/`ONE`/`=A`/`SA`/`RA`), flag ("Merker") logic
  (`UM`/`OM`/`UNM`/`ONM`/`=M`/`SM`/`RM`), timer logic and loading
  (`UT`/`OT`/`UNT`/`ONT`/`SVT`/`RT`, `LT`/`LMT`/`LW`), block-parameter logic
  (`UB`/`OB`/`UNB`/`ONB`), VS/KS block outputs (`=B`/`:B`/`SB`/`RB`),
  AND/OR bracketing (`U(`/`O(`/`)`), negation/no-op (`NEG`/`NOP`), forward
  jumps (`SPA`/`SPB`), and subprogram calls (`UP,PROBLEM,name;` /
  `UP,STEP,name;`).
- **Out of scope, deliberately:** TML, the separate, higher-level TELEPERM M
  language that STEP-M interoperates with (its own `SEQUENCE`/`STEP x`/
  `WAIT`/`UNTIL`/`OUT`/`END SEQUENCE` control-sequence syntax, and its
  `CALL X.name; GIVE ...; TAKE ...;` subprogram-call notation used *from*
  TML). Also out of scope: the internal definition syntax of `D,PROBLEM,name;`
  / `D,RESTART,name;` / `D,LAYOUT,name;` / `D,PICTURE,name;` blocks that
  STEP-M can call into via `UP,PROBLEM,name;` — only the call itself is
  modeled, not what such a called block's own body looks like. These are
  real, separate parts of the TELEPERM M AS 235 system documented in the same
  manual, just not STEP-M itself.
- **Simplifications documented honestly:** the manual gives several of its
  operand names different semantic labels depending on which instruction
  they appear in (e.g. `typ`/`nr`/`elna` in `UB,typ,nr,elna;` mean
  "block type"/"block name"/"binary I/O name", while the same slot shape in
  `LW,typ,nr,elna;` means "block name"/"data-set name"/"time-value
  variable") — this grammar enforces only the syntactic shape (identifier,
  number, or `*`), not those per-instruction semantic distinctions, since
  ANTLR has no way to express that without a much more elaborate
  context-sensitive grammar. Likewise, the manual gives specific numeric
  ranges for most operand numbers (e.g. hardware I/O numbers 0-2047 in the
  AS-220 operand range vs. 0-255 in AS-230) — this grammar accepts any
  non-negative integer rather than enforcing those ranges, since they vary
  by hardware/operand-range configuration rather than being fixed language
  syntax.

Entry rule: `program`
