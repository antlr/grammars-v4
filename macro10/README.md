# MACRO-10 Grammar

[MACRO-10](https://en.wikipedia.org/wiki/MACRO-10) is DEC's assembly
language and two-pass macro assembler for the 36-bit PDP-10, used under the
TOPS-10 and TOPS-20 operating systems on the DECsystem-10 and DECSYSTEM-20.
It is known in particular for its "extensive macro facilities" - user
callable macros with default and positional arguments, indefinite-repeat
constructs (`IRP`/`IRPC`), and user-defined pseudo-operators (`OPDEF`).

## Source

https://en.wikipedia.org/wiki/MACRO-10

## Specification

[*MACRO-10 Assembler Programmer's Reference Manual*](https://ia801605.us.archive.org/18/items/bitsavers_decpdp10TOguageHandbook021973AsmRefmacro_5710828/02_1973AsmRef_macro_text.pdf),
Digital Equipment Corporation, document DEC-10-AMZC-D, 7th edition, April
1972 (a scanned original, archived on archive.org from the bitsavers
collection). This is the primary source for this grammar: its own worked
examples throughout Chapters 1-3 are, in most cases, reproduced directly as
this grammar's example inputs. A later (1978) edition of the same manual is
also referenced from the Wikipedia article, at bitsavers.org, but that copy
returned an HTTP error while researching this grammar and could not be
read.

## Notes

MACRO-10 statements are "virtually format free" (no fixed columns), of the
shape `label: operator operand,operand;comment`, any of which may be
omitted; this grammar follows that shape directly (see `statement` and
`statementBody` in `MACRO10Parser.g4`).

This grammar deliberately does **not** enumerate the PDP-10's machine
instruction mnemonics, monitor (UUO) calls, or built-in extended
instructions (`JEN`, `HALT`, `JRSTF`, ...) as reserved keywords - those are
documented in a separate volume (the *PDP-10 System Reference Manual*),
number in the hundreds, and are, per the manual's own "order of statement
evaluation" table, resolved by a symbol-table lookup exactly like a
user-defined macro name or an `OPDEF`'d operator. All of them share one
syntactic shape (an operator followed by a comma-separated operand list),
so this grammar matches any identifier used that way via `genericStatement`
rather than by name. Only the assembler's own pseudo-ops (`RADIX`, `ASCII`,
`DEFINE`, `IRP`, conditional-assembly `IF*`, and so on) are reserved
keywords, since their operand syntax genuinely differs statement-to-
statement in a way that does need dedicated grammar rules.

Several specific simplifications and scope limits, each tied to a real
ambiguity or gap encountered while building and testing this grammar:

- **The radix-override qualifier is spelled with a caret (`^`), not an
  up-arrow.** The scanned manual renders this character ambiguously
  (something between "+" and "t" across different examples); the up-arrow
  is extremely likely to be the real character, since 1963-era ASCII (the
  charset PDP-10 terminals of this vintage used) placed "up arrow" at the
  code point "^" (caret) occupies today - the same well-known historical
  quirk this repository's `ecl` grammar documents for "_" (underscore,
  rendered as a left arrow in that language's own scanned 1972 manual).
- **The qualifier letter and the "B" shift operator are combined with
  their immediately adjacent digits at the lexer level** (`CARET_D`,
  `CARET_O`, `CARET_B`, `CARET_F`, `CARET_L`, and `NUM_B`/`NUM_K`/`NUM_M`/
  `NUM_G` in `MACRO10Lexer.g4`). Without this, a digit sequence glued
  directly to a following "B" (e.g. `10B32`, written with no space, exactly
  as the manual's own examples show it) would be swallowed whole by the
  general Radix-50 symbol rule as one ordinary symbol token, the same class
  of lexical-ambiguity problem this repository's `mlir` grammar solves for
  dimension numbers glued to their `x` separator.
- **A bracketed-expression left operand for the "B" shift operator is not
  supported**, e.g. `<MARK+SIGN>B<PT-XXV>`. Only the glued-digit form
  (`NB`, optionally preceded by a qualifier and/or a sign) is modeled; a
  bare letter "B" following a closing `>` cannot be told apart, at the
  lexer level, from an ordinary symbol spelled "B" without a dedicated
  character-level lookahead this grammar avoids for portability across its
  nine generated targets.
- **The apostrophe/single-quote concatenation operator (section 3.5) is
  not modeled.** A macro body may use a bare apostrophe to glue a dummy
  argument onto adjacent text (e.g. `JUMP'A`, which with `A` bound to `LE`
  generates `JUMPLE`); the same single-quote character pair also delimits
  an ordinary 6-bit (SIXBIT-style) word literal elsewhere. Telling these
  apart from a fixed, regular lexer grammar - a bare apostrophe with no
  matching close on the same line versus a pair of apostrophes delimiting
  a literal - is not reliably possible without risking a paired literal
  elsewhere on the same line being matched across unrelated text, so this
  grammar supports only the paired/literal form and not bare-apostrophe
  concatenation.
- **ASCII/ASCIZ/SIXBIT text, and the inline quoted-word literal, are
  restricted to three fixed delimiter characters**: `/`, `"`, and `'`. The
  real assembler allows the text's delimiter to be any non-blank character
  chosen by the programmer, repeated at both ends - a genuinely
  arbitrary-delimiter string literal is not expressible in a fixed,
  regular lexer grammar. All three of this grammar's fixed delimiters are
  independently confirmed in the manual's own examples (and in the
  Wikipedia "Hello, world!" example, which uses `/.../`).
- **`TITLE` and `SUBTTL` take a single `SYMBOL` token as their argument.**
  The manual documents their argument as up to 60 (`TITLE`) or 40
  (`SUBTTL`) characters of free text, which may include spaces and
  punctuation; this grammar only accepts an identifier-shaped name, not an
  arbitrary subtitle phrase.
- **`SYN`'s operands must be ordinary symbols, not pseudo-op keywords.**
  The manual documents that `SYN`'s second operand may become a synonym for
  a machine, assembler, or user-defined operator (including redefining one
  of this grammar's own reserved pseudo-op keywords, such as the manual's
  own example `SYN END,XEND`); since this grammar's pseudo-ops are fixed
  reserved words rather than ordinary rebindable symbols (see above), that
  specific redefinition case is not supported, though `SYN` between two
  ordinary mnemonic/macro names (e.g. `SYN FAD,ADD`) works normally.
- **A parenthesized operand suffix is generalized to a comma-separated
  list.** Normally it holds exactly one index-register expression (or, used
  alone, a single 36-bit word with its halves exchanged, per section
  1.9.3), but a macro invoked with a parenthesized argument list (section
  3.2) is written in exactly the same shape (e.g. `MOVEI X,L(FIRST,LAST)`,
  calling a two-argument macro `L` through what looks like an indexed
  address). The real assembler tells these apart by a symbol-table lookup
  (is the preceding name a macro?), which this grammar does not model, so
  it simply accepts either shape wherever the other is expected.
- **Macro default-argument values and the `IFIDN`/`IFDIF`/`IFB`/`IFNB`
  character-string arguments are matched as an opaque, bracket-balanced
  run of tokens**, not as nested statements - both compare or substitute
  raw text rather than parsed code, so they can legally contain things
  (bare punctuation, partial expressions) that would not otherwise parse as
  a statement.
- **A bare 36-bit octal value split into two space-separated half-words
  with no operator between them** (a notation this grammar's own research
  encountered in one transcribed example, representing raw assembled
  output rather than source to feed back into the assembler) is not
  modeled; ordinary `OCT`/`DEC`/expression syntax is used for numeric data
  throughout this grammar's examples instead.
- **`include`-like directives are out of scope.** This manual, unlike some
  later systems, does not document any pseudo-op for drawing in a separate
  source file (`SEARCH` only extends symbol-table scanning, not file
  inclusion), so none is modeled.

Entry rule: `program`

