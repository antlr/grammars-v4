# A+ Grammar

[A+](https://en.wikipedia.org/wiki/A%2B_(programming_language)) is an
array programming language derived from APL, developed at Morgan
Stanley and later released as free software (`aplus-fsf`). Unlike
classic APL, A+ is designed to be written on a plain ASCII keyboard:
every scalar and structural primitive function is an ordinary ASCII
punctuation character, functions are first-class values, and the
language includes primitives for building graphical widgets (windows,
buttons, menus, and so on).

## Source

- https://en.wikipedia.org/wiki/A%2B_(programming_language)
- https://sources.debian.org/src/aplus-fsf/ (the free-software release
  of A+, packaged for Debian as `aplus-fsf`)

## Specification

- A+ Language Reference Manual (Debian-hosted `aplus-fsf` package docs):
  https://sources.debian.org/src/aplus-fsf/4.22.1-10.1/src/html/APlusRefV2_3.html
  - Syntax chapter: https://sources.debian.org/src/aplus-fsf/4.22.1-10.1/src/html/APlusRefV2_5.html
  - Control Statements chapter: https://sources.debian.org/src/aplus-fsf/4.22.1-10.1/src/html/APlusRefV2_12.html
  - Quick Reference appendix: https://sources.debian.org/src/aplus-fsf/4.22.1-10.1/src/html/APlusRefV2_63.html
- "The Syntax of A+" tutorial: https://www.metalevel.at/unicapl/Syntax.pdf

Local copies of the pages/documents this grammar was built against are
saved under `docs/` in this directory (`Syntax-of-Aplus.pdf`,
`APlusRefV2_3-Overview.html`, `APlusRefV2_5-Syntax.html`,
`APlusRefV2_12-ControlStatements.html`, and
`APlusRefV2_63-QuickReference.html`).

## Scope

This grammar supports:
- Assignment with the ASCII underscore (`x_5`), and system names, which
  are also underscore-prefixed (`_argv`).
- Scalar and structural primitive functions as a single generic token
  class (`+ - * % ^ ~ , # ! ? < > = |`), applied monadically or
  dyadically depending on whether an operand precedes them -- A+ itself
  does not distinguish these at the syntax level either; see the
  "Infix Notation and Ambivalence" section of the Syntax tutorial.
- The Reduce/Replicate (`/`), Scan/Expand (`\`), Rank (`@`), and
  Inner/Outer Product (`.`) operators, attached as a suffix to a
  function to form a derived function (e.g. `+/`, `+\`, `+@1`).
- Numeric literals, including decimals and scientific notation, and
  negative literals with a leading `~` (this grammar's own ASCII
  stand-in for A+'s distinct "high minus" glyph).
- Character-vector (string) literals in single quotes.
- Symbol constants (`` `name ``), the Null (`()`), qualified names
  (`.name`, `name.name`), and strand (vector) notation (`1 2 3`).
- Array bracket indexing, e.g. `m[1;]`, `m[;2]`, `m[;]`.
- User-defined function definitions in all three header forms --
  monadic (`f a:...`), dyadic (`a f b:...`), and general
  (`f{a;b;c}:...`) -- and niladic/dependency definitions (`f:...`).
- The structured control statements described in the "Control
  Statements" chapter: `if`, `if ... else`, `while`, `do` (monadic and
  dyadic), and `case`. A+ has no unstructured branch/goto primitive
  (unlike classic APL's `->`); these statements replace it.
- The `&` execution-stack self-reference, used for recursion inside a
  function body (`&{n-1}`).
- System commands (`$name ...`), recognized as a whole-line token since
  their argument syntax is command-specific and outside this grammar's
  scope.
- Comments, introduced by a double quote and running to the end of the
  line.

Graphical widget-building primitives (windows, buttons, menus, and so
on) are, syntactically, just ordinary function calls (e.g.
`window{...}`, `button{...}`) and so need no dedicated grammar support;
see `examples/widget.apls`.

## Notes

- A+'s reference manual permits an embedded underscore inside an
  ordinary user name (e.g. `a_1c`). Because this grammar also uses a
  bare underscore as the assignment operator and as the system-name
  prefix, `NAME` here is restricted to plain alphanumeric identifiers
  (no embedded underscore), so that `x_1` is unambiguously "assign 1 to
  x" rather than a single three-character name.
- A+ also permits double-quoted character constants. This grammar
  reserves the double quote for comments instead (matching both the
  Syntax tutorial's prose description of the comment marker and the
  "comment \"" / "lamp \"" entries in its published ASCII-input
  mapping), so character constants here use single quotes only.
- As with this repository's other array-language grammars (`apl`, `j`,
  `k`), resolving whether a bare name denotes a variable or a
  user-defined function requires a symbol table, which is outside the
  scope of a context-free grammar; this grammar does not attempt that
  resolution.

Entry rule: `program`
