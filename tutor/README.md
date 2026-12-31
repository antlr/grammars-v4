# TUTOR Grammar

[TUTOR](https://en.wikipedia.org/wiki/TUTOR) is the authoring language for
PLATO, the pioneering computer-based education system built at the
University of Illinois starting in the 1960s. Lesson authors used TUTOR to
write interactive lessons: a `unit` describes a screen display (text,
line drawings, animations), the student's possible responses, and how the
lesson judges those responses (`answer`/`wrong`, numeric/algebraic
judging, vocabulary matching, etc.) and branches to other units. TUTOR is
historically significant as one of the earliest widely used authoring
languages purpose-built for interactive instruction.

## Source

[PLATO (computer system)](https://en.wikipedia.org/wiki/PLATO_(computer_system)),
University of Illinois Computer-based Education Research Laboratory (CERL).

## Specification

[*The TUTOR Language*, Bruce Arne Sherwood, Control Data Education
Company, 1977/1978 edition](https://data.atariwiki.org/DOC/The%20TUTOR%20Language%201978%20ocr.pdf)
-- the canonical TUTOR manual, hosted (OCR'd) on AtariWiki's PLATO
archive. A local copy used while building this grammar is saved at
`docs/the-tutor-language-sherwood-1978.pdf`.

## Notes

This grammar is built from and checked against the chapters covering the
language's core: Chapter 1 ("Introduction" -- `unit`/`at`/`write`/`draw`/
`arrow`/`answer`/`wrong`/`back`/`help`/`next`/`nextnow`), Chapters 2-3
(display/animation commands -- `size`, `rotate`, `pox`, `vector`,
`circle`, `pause`, `time`, `catchup`, `erase`, `mode`), Chapter 4 ("Doing
Calculations in TUTOR" -- `define`, `calc`, iterative `do`), Chapter 5
("Sequencing of Units" -- `imain`, `helpop`), Chapter 6 ("Conditional
Commands" -- conditional `mode`, `goto`, `if`/`elseif`/`else`/`endif`),
and Chapters 7-8 ("Judging Student Responses" / "More About Judging" --
`specs`, `long`, `list`, `judge`, `match`, `storen`, `ansv`/`wrongv`,
`ansu`/`wrongu`/`storeu`, `exact`/`exactc`, `answerc`, `concept`/
`vocabs`, `bump`, `put`, `jkey`, `join`, `keytype`, `group`). The command
set implemented (`TutorLexer.g4`) is not exhaustive -- real TUTOR grew to
several hundred commands over its history -- but covers every command
family discussed in detail in those chapters.

### How column/indentation significance is handled (and simplified)

TUTOR's defining, unusual feature is that a statement is really two
things placed in two screen columns: a **command** word starting at the
author's left margin, and a **tag** that the author aligns (with the
PLATO keyboard's TAB key) at a fixed column to its right; the tag runs to
the end of the line or continues on further lines. Separately, the manual
also documents a **nesting-indentation** convention for `if`/`elseif`/
`else`/`endif` blocks: each statement inside such a block is indented,
"with an initial period identifying them as indented statements" (the
manual itself notes this format "may change" and says to consult
on-line PLATO aids for the current convention, so even Sherwood treats it
as somewhat provisional).

ANTLR has no portable, per-target way to track absolute screen-column
position across the nine targets this grammar is generated for (Cpp, Go,
Python3, JavaScript/TypeScript, etc. have no shared notion of "current
output column"), so this grammar does not attempt true column tracking.
Instead:

- `TutorLexer.g4` switches mode at the **start of each physical line**.
  If the line begins with one of TUTOR's reserved command words, that
  word becomes a `COMMAND` token (`UNIT`, `AT`, `WRITE`, `IF`, `CALC`,
  `JUDGE`, ...) and the rest of the line becomes a single `TAG_TEXT`
  token -- i.e., the command/tag *column* distinction is recovered
  structurally (first word vs. rest-of-line) without needing to know
  what character column either one is printed in.
- A line that does **not** begin with a recognized command word becomes
  a `TEXT_LINE` (+ optional `CONT_TEXT`) token pair, used by the parser
  as a continuation of a preceding multi-line tag (e.g. a `write`
  paragraph or a long `answer` synonym list) or as a standalone line the
  grammar doesn't otherwise classify.
- The manual's leading-period nesting indentation is tokenized as a
  leading `INDENT` run (one or more `.` characters) before the
  command/text that follows on the same line; the parser records that a
  statement was indented (`statement: INDENT? command TAG_TEXT? NEWLINE`)
  but, like the manual itself, does not enforce *which* indentation level
  corresponds to which enclosing `if`/`elseif`/`else` -- that nesting
  discipline is left to the author, exactly as in real TUTOR.
- A command's tag content (the judging/branching logic: logical
  expressions, numeric/algebraic answer specs, synonym-parenthesized
  word lists, etc.) is captured as opaque text (`TAG_TEXT`), not parsed
  into TUTOR's own expression/judging grammar -- doing that properly
  would again require the same column/context tracking this grammar
  deliberately avoids, and is out of scope here.

Other simplifications: comment lines (`*` or `$$` as the first
non-blank character of a line) are discarded by the lexer, matching the
manual's comment conventions; a `$$` trailing comment *after* real tag
content on the same line is **not** stripped and remains part of the
`TAG_TEXT` token verbatim, since separating it would need the same
per-column context this grammar avoids tracking. The command keyword set
is a representative subset of the full historical TUTOR vocabulary (see
above), not the complete list PLATO eventually grew to support.

Entry rule: `lessonFile`
