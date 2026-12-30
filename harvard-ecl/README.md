# ECL (EL/1) Grammar

**ECL** (also referred to by the name of its underlying language, **EL/1**,
"Extensible Language") was an extensible, ALGOL-like high-level programming
language and interactive development environment developed at Harvard
University's Center for Research in Computing Technology in the early 1970s
by Ben Wegbreit and colleagues (Benjamin Brosgol, Glenn Holloway, Charles
Prenner, Jay Spitzen, Judy Townley, and others). It was used primarily for
research and teaching in programming language design and programming
methodology, and was said to also be used at some government agencies.

This is **not** the unrelated HPCC Systems / LexisNexis "ECL" data-centric
big-data language, nor emitter-coupled logic. See
[Wikipedia: ECL programming language](https://en.wikipedia.org/wiki/ECL_programming_language)
for an overview of this Harvard system.

## Source

https://en.wikipedia.org/wiki/ECL_programming_language

## Specification

There is no modern, officially hosted language specification for ECL/EL/1.
This grammar was built directly from the language's own primary-source
1970s documentation, scanned and transcribed decades later:

- [*ECL Programmer's Manual*](https://www.saildart.org/MANUAL.ECL%5BNET,GUE%5D),
  Ben Wegbreit, Ben Brosgol, Glenn Holloway, Charles Prenner, and Jay
  Spitzen, Harvard Center for Research in Computing Technology, September
  1972 draft (a later edition was published as Report 23-74, December
  1974). This is the primary source for this grammar, including its own
  formal grammar appendix. The file is served as plain text (from a 1970s
  character-oriented scan/transcription) inside an HTML wrapper.
- A second, partial copy of the same September 1972 draft (covering only
  its introductory sections) is at
  https://www.saildart.org/WEE%5BNET,GUE%5D and was used only to
  cross-check the first document; it adds no additional syntax.

These are historical archival transcriptions, not a maintained reference,
and the Harvard CRCT report itself calls the September 1972 text a "draft."
Several other primary documents exist (e.g. Wegbreit's 1971 DTIC technical
report "The ECL Programming System," and a HOPL.info catalog entry) but
could not be fetched while writing this grammar (DTIC returned HTTP 403;
HOPL.info's TLS certificate had expired) and so were not used.

## Notes

EL/1's defining feature is syntactic extensibility: new operators (with
arbitrary user-chosen names, fixity, and numeric priority) and new modes
(types) with user-defined parsing behavior could be declared at run time.
A static ANTLR4 grammar cannot represent a language whose concrete syntax
can change while the program that defines the change is itself being read,
so this grammar instead targets the language's **built-in** syntax and
operators as documented in the manual, and does not attempt to parse
arbitrary user-declared operators/modes with their own custom syntax. This
mirrors, for a language that is extensible by design, the same kind of
scope decision this repository makes for embedded or host-language DSLs
(see other grammars' notes on scoping to a tractable, self-contained
sub-language).

Specific decisions and simplifications, with their source:

- **`AND`, `OR`, `NOT`, `GT`, `GE`, `LE`, `LT`, and `IE` are fixed
  keywords here, not rebindable identifiers.** In the real system these are
  ordinary identifiers bound by the standard environment to built-in
  prefix/infix operator procedures - exactly as extensible as any
  user-declared operator - rather than reserved syntax words (indeed, none
  of them appear in the manual's Appendix D list of the language's 47 truly
  reserved identifiers). Since this grammar does not model user-declared
  operators at all, fixing these specific names as keywords, with the
  fixed built-in priorities below, is the simplest way to parse real
  programs that rely on the standard environment's bindings for them.
- **Operator precedence** (loosest to tightest) follows the numeric
  priorities given in the manual's built-in-operator listing (section 4):
  assignment `<-`/`<=` (50) < `OR` (100) < `AND` (125) < relational `GT`
  `GE` `LE` `LT` `=` (150) < additive `+` `-` `::` (175) < multiplicative
  `*` `/` (200) < the comment/identity operators `IE` `/*` `*/` (253, the
  tightest-binding built-in infix operators) < unary prefixes (`-`, `NOT`,
  `IE`, `/*`) < postfix selection/call < primary. The manual states a
  general rule that prefix operators bind tighter than any infix operator,
  which is how the unary tier is placed. Two confirmations straight from
  the manual's own grammar appendix: `<=` is `INFIX 50` and `::` is
  `INFIX 175`.
- **The conditional form (`test -> consequent`) is omitted.** It is
  mentioned only in passing, outside the verbatim-confirmed parts of the
  manual actually read while writing this grammar, and its exact syntax
  and precedence could not be independently confirmed, so it is left out
  rather than guessed at.
- **The "not equal" relational operator is omitted.** The manual mentions
  one exists (distinct from `=`), but its exact source spelling is
  illegible in the available transcription (rendered ambiguously as what
  may be a corrupted "≠"), so it is left out rather than guessed at.
- **Comments are modeled as ordinary prefix/infix operators, not as
  skippable lexer trivia.** `IE` and `/*` are declared in the manual as
  identity procedures (`EXPR(a:ANY;ANY)(a)`) usable as both a prefix and
  an infix operator at priority 253, and `*/` as an infix-only operator at
  the same priority whose left operand is unevaluated - which is how the
  manual's own `/* text */ code`-style block comments and `code IE 'text'`
  trailing-remark style comments actually parse: as ordinary (if unusually
  high-priority) operator applications, not as a separate comment syntax.
  This grammar matches that directly in the expression grammar rather than
  skipping comment text in the lexer; it does not attempt to model that
  evaluating them discards one operand's value, since that is a run-time
  semantic, not a syntactic one.
- **Identifiers are restricted to letters, digits, and underscore.** The
  manual's text (read through a 1970s scan/OCR transcription) describes an
  additional identifier character rendered ambiguously (as what looks like
  a left-arrow-backslash sequence). This is almost certainly the pre-1967
  ASCII character placed where "_" (underscore) sits in modern ASCII,
  commonly mis-rendered by later scans/terminals as a left arrow - the same
  well-known historical ASCII quirk responsible for the "←" seen standing
  in for "<-" (assignment) and for "_" throughout this kind of document.
  This grammar therefore allows underscore in identifiers and does not
  attempt to support any other non-alphanumeric identifier character.
- **`STRUCT(...)` field syntax is a best-effort reconstruction.** The
  manual confirms the overall shape `STRUCT ( structlist )` in its formal
  grammar appendix but the detailed field syntax inside `structlist` was
  not among the parts of the manual read for this grammar. This grammar
  models each field as `name : mode`, mirroring every other place in the
  language where a name is bound to a mode (`DECL`, `EXPR` parameters).
- **`PROC(...)` is modeled identically to `EXPR(...)`.** The manual's
  formal grammar gives both the same shape
  (`EXPR ( exprl ; form ) spec` / `PROC ( proclist ; form ) spec`); any
  difference in what `proclist` allows versus `exprl` was not among the
  parts of the manual read for this grammar, so this grammar does not
  distinguish them.
- **`GOTO` is treated as a reserved keyword** (`GOTO label`), even though
  it does not appear in the manual's Appendix D list of truly reserved
  identifiers. Like `AND`/`OR`/etc. above, `GOTO` is presumably an ordinary
  identifier bound to a built-in prefix operator in the standard
  environment; fixing it as a keyword is this grammar's way of supporting
  the one documented usage pattern (`GOTO loop`, with no parentheses)
  without modeling arbitrary parenthesis-free (`NOFIX`) procedure calls in
  general, which would require knowing, for every identifier, whether the
  standard environment happens to bind it `NOFIX` - information this
  grammar does not have for identifiers besides `GOTO`.
- **A real literal requires at least one digit after the decimal point**
  (so `3.14` is a real literal, but a bare trailing-dot form is not
  supported). There is no confirmed evidence in the parts of the manual
  read for this grammar that EL/1 allows a bare trailing decimal point, so
  this is not known to drop any real syntax; it is called out here only
  because the same restriction was a deliberate, confirmed simplification
  in other grammars worked on in this repository.
- **The `GENERIC(...)` form's `genstat` separator is an assumption.** The
  manual's formal grammar confirms the overall shape
  (`GENERIC ( fmstr ) genbody sem END`, with each `genstat` one of
  `[fmstr] => form`, `[fmstr] form => form`, or `form => form`) but the
  exact separator between successive `genstat`s in `genbody` was not
  pinned down in the parts of the manual read for this grammar; this
  grammar separates them with `;`, with an optional trailing `;` before
  `END`.
- **Sections 2.13 (user-defined mode behavior via `::`, `LOWER`, `LIFT`,
  `FLUSHMD`), 2.12's `GENERIC` dispatch semantics, and Section 5's system
  routine library (`LIB.ECL`, `TRACE.ECL`, etc.) are out of scope.** These
  are documented in the manual as runtime library behavior and advanced,
  "very technical" mode-system features, not additional surface syntax, so
  leaving them unmodeled does not drop any confirmed grammar productions.

Entry rule: `program`
