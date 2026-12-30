# CLARION Grammar

[Clarion](https://en.wikipedia.org/wiki/Clarion_(programming_language)) is a
commercial, proprietary fourth-generation programming language (4GL) and
integrated development environment for database applications, originally
from Clarion Software/TopSpeed and later owned and developed by
SoftVelocity. It is column-sensitive (indentation and column position carry
structural meaning in the original compiler) and is built around structured
blocks such as `PROGRAM`/`MAP`/`MODULE`, `PROCEDURE`/`ROUTINE`,
`CODE` sections, and `IF`/`LOOP`/`CASE` control structures, each closed with
an explicit `END` (the modern, "structured", Clarion 6+/Windows dialect this
grammar targets, as opposed to the older period-terminated DOS/CPT dialect).

## Source

[SoftVelocity](https://www.softvelocity.com/) is the current owner and
publisher of Clarion.

## Specification

No current, officially vendor-hosted copy of the Clarion Language Reference
Manual could be found or verified while building this grammar. The manual
does circulate online (e.g. a "Language Reference Manual" and an "Advanced
Topics & Reference Guide," both carrying a `COPYRIGHT 1994-2003 SoftVelocity
Incorporated` notice) as third-party uploads on Scribd, for example
<https://www.scribd.com/document/305211591/Language-Reference-Manual> and
<https://www.scribd.com/doc/102872997/AdvancedTopics-ReferenceGuide>. These
pages are included here for completeness because their content does appear
to be the genuine SoftVelocity manual, but **their provenance is not
vendor-verified** (they are not hosted by SoftVelocity itself), and in
practice only the title/page-count/description metadata could be fetched
without a Scribd login — the actual manual body text behind that wall could
not be read or checked against while writing this grammar. Treat those links
as a pointer for further reading, not as a verified source this grammar was
checked against.

This grammar was instead built from, and checked against, material that
could actually be fetched and read in full:

* [Rosetta Code, "100 doors," Clarion section](https://rosettacode.org/wiki/100_doors)
  — a complete, syntactically real Clarion program (freely readable, no
  login wall, published under Rosetta Code's open license). Saved locally
  at `docs/rosettacode_100doors_clarion.md`. This is the single most
  valuable source found: it confirms `PROGRAM`/`MAP`/`END`, `EQUATE`, `DIM`
  array declarations, `BYTE`/`CSTRING` data types, a `WINDOW` structure with
  nested controls and comma-separated (including positionally omitted)
  attributes, the `CODE` section, nested counted `LOOP ... END` with
  `TO`/`BY`, the `:=:` deep-assignment/swap operator, `=` as plain
  assignment, `CHOOSE()`, `FORMAT()`, `&` string concatenation, and the
  `OPEN`/`ACCEPT ... END`/`CLOSE`/`RETURN` window idiom.
* [GitHub: fushnisoft/ClarionClasses README](https://github.com/fushnisoft/ClarionClasses/)
  — a public, freely readable repository of real `.clw`/`.inc` Clarion
  source, whose README reproduces a minimal program confirming
  `PROGRAM`/`Include(...),ONCE`/`MAP ... END`/`CODE`/`IF ... END`. Saved
  locally at `docs/github_clarionclasses_readme_excerpt.md`.
* [textfiles.com / discmaster mirror of a 1994 Clarion Application Generator
  help-text export](https://discmaster.textfiles.com/view/9344/Shareware%20Overload%20Trio%20Volume%202%20%28Chestnut%20CD-ROM%29.ISO/dir42/c7105.zip/CLARION.TXT)
  — genuine period Clarion documentation, freely readable with no login
  wall. Used only as supporting, cross-checked evidence (it predates the
  Windows/structured dialect this grammar targets) for PICTURE-style format
  tokens (`@N6v2`, `@D1`, `@T1`, ...) and a handful of statement/function
  names. Saved locally at
  `docs/textfiles_clarion_application_generator_help_excerpt.md`.

Everything else in the grammar not directly traceable to one of the three
fetched sources above (e.g. the exact shape of `CASE`/`OF`/`OROF`/`END`,
`PROCEDURE`/`ROUTINE` declarations with their own data/`CODE` sections, and
the general `IF`/`ELSIF`/`ELSE`/`END` and `DO <routine>` forms) reflects
general, long-established knowledge of the language rather than a document
this grammar could be directly checked against; it was not invented from
nothing, but it also was not verified line-by-line against an authoritative
spec the way the repository's conventions would prefer. Treat this grammar
as a reasonable best-effort approximation of modern Clarion syntax, not as
a certified implementation of SoftVelocity's own reference.

## Notes

* This grammar does not track column position. The real Clarion compiler is
  column-sensitive (e.g. a label starting in column 1 vs. an indented
  attribute/body line carries meaning), but — consistent with other
  position-independent grammars in this repository (e.g. `natural/`) — this
  grammar instead relies purely on structural keywords (`PROGRAM`, `MAP`,
  `MODULE`, `PROCEDURE`, `ROUTINE`, `CODE`, `END`, etc.) to delimit
  structures, and accepts any whitespace/indentation between them.
* Only the modern Clarion 6+/Windows "structured" dialect is targeted
  (every block closed with an explicit `END`). The older DOS/CPT dialect,
  which terminates many statements with a trailing period and uses
  different loop/case idioms (e.g. `LOOP ... NEXT`), is out of scope, except
  for the one-line `IF <expr> THEN <stmt>.` form, which both dialects share
  and which this grammar supports as a second alternative alongside the
  block `IF ... END` form.
* Comments are only the `!` end-of-line form. Clarion's line-continuation
  character (`|` at end of line) is recognized and discarded as
  whitespace; no other continuation or embed-point syntax is modeled.
* Data declarations are modeled generically as `label? type(args) ,attr*`
  with an optional nested structure body (used for `WINDOW`, `GROUP`,
  `QUEUE`, `RECORD`, `FILE`, and `KEY` structures, all of which are really
  "a type with nested fields, closed by END" from a pure-syntax point of
  view). Type names and attribute names (`STRING`, `DECIMAL`, `BYTE`,
  `WINDOW`, `AT`, `USE`, `BOXED`, `CENTER`, ...) are not reserved keywords;
  they parse as ordinary identifiers, which is necessary because the same
  words are reused as both procedure/attribute names and ordinary
  identifiers throughout real Clarion code, and the grammar has no semantic
  phase to disambiguate them.
* `EQUATE`, `DIM`, and most intrinsic function names (`FORMAT`, `CHOOSE`,
  `MESSAGE`, `CLEAR`, ...) are likewise ordinary identifiers/calls, not
  reserved keywords — only the structural keywords that actually change how
  the grammar must parse (`PROGRAM`, `MEMBER`, `MAP`, `MODULE`, `END`,
  `INCLUDE`, `ONCE`, `PROCEDURE`, `FUNCTION`, `ROUTINE`, `RETURN`, `CODE`,
  `IF`/`THEN`/`ELSIF`/`ELSE`, `LOOP`/`WHILE`/`UNTIL`/`TO`/`BY`/`BREAK`/`CYCLE`,
  `CASE`/`OF`/`OROF`, `DO`, `ACCEPT`, `AND`/`OR`/`NOT`, and `TRUE`/`FALSE`)
  are reserved.
* Assignment supports all three forms seen in real code: `=` (plain
  assignment, also the equality operator inside an expression), `:=`
  (inline/expression assignment), and `:=:` (the deep/"swap" assignment used
  on whole arrays, groups, queues, and records).
* `ACCEPT ... END` (the window event-pump loop) is modeled as a minimal
  block, since it appears in the Rosetta Code 100-doors example; the full
  set of `ACCEPT`-scoped constructs (`CASE EVENT()`/`CASE FIELD()` embed
  points, `CYCLE`/`SELECT`, etc.) is not separately modeled beyond the
  general statement grammar.
* Ambiguities deliberately left unresolved: the grammar does not attempt to
  disambiguate `=` as assignment vs. equality beyond the ordinary
  statement/expression grammatical position it occurs in (Clarion itself
  resolves this positionally, as this grammar does).

Entry rule: `program`
