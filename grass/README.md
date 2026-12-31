# GRASS Grammar

[GRASS](https://en.wikipedia.org/wiki/GRASS_(programming_language))
(GRAphics Symbiosis System) is a 1970s interactive scripting language for
real-time 2D/3D vector-graphics animation, created by Tom DeFanti for his
1973/74 Ohio State University PhD dissertation and later extended at the
University of Illinois at Chicago Circle. It ran on a PDP-11/45 driving a
Vector General 3D display, controlling named vector-graphics "pictures" via
commands and user-defined "macros," with live analog-input devices (dials,
joysticks, slide potentiometers) usable as a real-time performance
instrument. GRASS is historically notable for having been used by Larry Cuba
to produce the Death Star briefing-room animation in the 1977 film *Star
Wars*.

## Source

Tom DeFanti and the [Electronic Visualization Laboratory
(EVL)](https://www.evl.uic.edu/), University of Illinois at Chicago.

## Specification

Tom DeFanti, ["The Digital Component of the Circle Graphics
Habitat"](https://www.evl.uic.edu/documents/cgh-defanti.pdf), Proceedings of
the 1976 National Computer Conference (AFIPS), pp. 195-203. This is the one
surviving academic paper that documents GRASS's actual command and macro
syntax in detail.

A local copy is saved at `docs/cgh-defanti-1976.pdf` (the source PDF is a
scanned document with no text layer; it was OCR'd to recover the syntax
examples this grammar is built from) since a link to a single scanned PDF on
a university lab's documents directory is exactly the kind of source that
can move or go dead.

## Notes

This is a documented-subset grammar, not a grammar checked against a full
language reference. DeFanti's 1976 paper states plainly that the precise
per-command argument syntax is "contained in the on-line HELP file, a copy of
which may be had on request" — that HELP file is not available anywhere
online, and no other primary GRASS documentation (manuals, source code, or
the system itself) appears to survive in public form. This grammar therefore
implements exactly the syntax the paper shows explicitly:

- The two general command forms: `COMMANDNAME ARG1,ARG2,...` and
  `VARIABLE=EXPRESSION`, with `;` separating multiple commands on one line
  and a command otherwise terminated by CRLF.
- Named macros (`name:<cmd1\ncmd2...>`) and unnamed, auto-executing,
  self-deleting macros (`<cmd1...>`), invoked via `DO name`, `CALL name`
  (the compiled form), or a bare `name`, optionally with comma-separated
  parameters.
- Control flow: `SKIP n` / `SKIP label`, `IF VARIABLE=EXPRESSION,ANY
  COMMAND` (relational operators spelled `GT`, `LT`, `EQ`, `NE`, or `=`),
  and `ONERROR VARIABLE,ANY GRASS STATEMENT` for asynchronous error
  trapping.
- `DOLOOP MAC1,MAC2,...` round-robin parallel macro execution (macro
  arguments may be named macros or inline unnamed macros).
- `PROMPT "literal",EXPRESSION,...` for typed output and `INPUT $A` /
  `INPUT FA` for interactive string/numeric input.
- String-variable macro execution: a string variable (`$A`-`$Z`) assigned
  macro text and then referenced alone on a line executes it.
- Every command named in the paper's body text (`MOVE`, `SCALE` and its
  `/X`, `/Y`, `/Z` forms, `SETINT`, `SETCUT`, every documented `ROTATE`
  arity and its `/D`, `/X`, `/Y`, `/Z` forms, `PATHMOV`, `SMOOTH`, `PERSP`,
  `CLIP`, `WINDOW`, `SHADE`, `SOFT`, `GETPOINT`, `ZAPPOINT`, `PUTPOINT`,
  `GROUP`, `TREE`, `DELETE`, `GETDSK`, `COPY`, `SEARCH`, `LIST`, `TRACE`,
  `VIP`, `RESUME`), accepted generically as `COMMAND arg,arg,...` rather
  than with hand-enumerated per-command arities, since the paper does not
  give exact argument grammars for most of them beyond the handful of
  worked examples it shows.
- The fixed, prenamed variable classes: local macro variables (`LA`-`LZ`
  fixed, `EA`-`EZ` floating); global variables (`A`-`Z`, `VA`-`VZ`,
  `WA`-`WZ` fixed; `FA`-`FZ` floating; `$A`-`$Z` string; `AA`-`AZ`
  fixed-and-floating arrays); and the analog/digital device variables
  (`D0`-`D9` dials, `S0`-`S9` slide potentiometers, `JX`,`JY`,`JZ`,
  `KX`,`KY`,`KZ` joysticks, `P0`-`P3` extra dials, `TX`,`TY`,`TZ` tablet,
  `FS0`-`FS15` function switches, `OA`-`OH` analog outputs).

Scope decisions, documented here rather than silently assumed:

- Picture, macro and label names are accepted as a generic alphanumeric
  token (`NAME`), since the paper's own examples include names starting
  with a digit (e.g. `3DAXES`). The lexer's fixed-form variable tokens
  (`LA`-`LZ`, `D0`-`D9`, etc.) take priority over this generic token by
  maximal-munch length, so a picture/macro name that happens to collide
  exactly with one of those fixed two-character forms (e.g. a picture
  literally named `D0`) is out of scope.
- `GT`, `LT`, `EQ`, `NE` and the statement keywords (`DO`, `CALL`,
  `SKIP`, `IF`, `ONERROR`, `DOLOOP`, `PROMPT`, `INPUT`) are reserved
  words recognized everywhere, not only in the statement position the
  paper shows them in; a picture/macro name identical to one of these
  words is likewise out of scope.
- Array indexing syntax for `AA`-`AZ` is not shown anywhere in the
  surviving paper, so array variables are accepted as plain variable
  references without an index/subscript form.
- The worked "butterfly rotation" example's `GROUP` line is garbled in
  the OCR'd source (`GROUP 8DAXES, / BFLY1,SAM BFLY2`, split across a
  comment aside in the original two-column layout); it is reconstructed
  here as `GROUP 3DAXES,BFLY1,SAM,BFLY2` (group pictures `3DAXES`,
  `BFLY1` and `BFLY2`, naming the resulting group `SAM`), consistent with
  the surrounding prose ("group and call the group 'SAM'").
- Comment syntax is not documented anywhere in the paper and is not
  implemented.

Entry rule: `program`
