# IMP-77 Grammar

**IMP-77** is a systems programming language designed and implemented by
Peter S. Robertson at the Department of Computer Science, University of
Edinburgh, as the successor to the original EMAS "IMP" language. It was
widely used on DEC PDP-10/DECsystem-10/20 systems (notably for the
Edinburgh Multi-Access System, EMAS) through the 1970s-80s for systems
and applications programming.

## Source

https://github.com/PDP-10/IMP-77

## Specification

[*The IMP-77 Language: A Reference Manual*](https://raw.githubusercontent.com/PDP-10/IMP-77/master/manual/The_IMP-77_Language-1977.txt),
Peter S. Robertson, University of Edinburgh, first edition, December
1977. This is a plain-text OCR transcription of the scanned manual (also
available as a PDF in the same repository, and as later 1983/1986
editions); the OCR is noisy at the character level in places (e.g.
underlined keywords render as runs of underscores, and some letters are
misrecognized), so this grammar was built by reading entire sections in
context and cross-checking the OCR's wording against the manual's own
worked examples, rather than trusting isolated characters.

The repository's `manual/A_Syntactic_and_Semantic_Definition_of_the_IMP_Language.pdf`
would likely have been a more authoritative source (a formal syntax and
semantics definition), but it is a scanned document with no usable OCR
text layer at all (its PDF pages are plain JPEG scans), and could not be
read for this grammar.

## Notes

IMP-77's own layout conventions (section "Program Layout Conventions")
state that, outside of quoted text, spaces are not significant and may
be inserted anywhere "to improve legibility" - including *inside* a
single identifier or numeric constant (the manual's own examples of
legal identifiers include `CASE 1`, `CASE 2`, `CASE 2B`, and of legal
decimal constants include `100 000 000`). **This grammar does not
support that** - identifiers and numeric constants here are each a
single contiguous run of characters with no embedded spaces, since a
conventional whitespace-delimited lexer (which this grammar, like every
other grammar in this repository, relies on) cannot represent a token
whose own internal spacing is insignificant without much more invasive
machinery. All of this grammar's own example inputs avoid embedded
spaces in identifiers and numbers as a result.

Other specific decisions and simplifications:

- **Underlined keywords are written as plain lower-case keywords**,
  exactly as the manual's own convention describes ("In this manual,
  keywords are in lower case and underlined") and exactly as its `%`
  underlining-shift-character mechanism is documented to produce when
  applied to an ordinary keyword spelling.
- **The continuation marker "c"** (a statement may continue onto the
  next physical line if the line ends with the single letter `c`) is
  modeled by having the lexer skip a lone `c` immediately followed by a
  newline. Since a real, one-character identifier legally spelled `c`
  is otherwise valid IMP, a line whose entire content is just that one
  identifier used as a bare instruction is ambiguous with this
  continuation marker; this grammar always treats that case as
  continuation, per the manual's own description of `c`'s intended use.
  Continuation after a trailing comma (used throughout multi-line
  initializer lists) is instead modeled directly in the parser, by
  allowing an optional run of newlines after every list-separating
  comma.
- **Declarations may be given a label**, even though the manual
  explicitly says labels apply only to "any statement, excluding
  declarations." This grammar does not enforce that restriction.
- **The record-element-selection operator is written `_`
  (underscore)**, exactly as given in the manual's own examples (e.g.
  `R_LINK_LINK_X`) - this is a real IMP-77 operator character, not a
  transcription guess, and is why identifiers themselves cannot contain
  an underscore (the manual's own rule: letters and digits only).
- **Declarator forms for pointer/array-pointer variables** (`{type}
  name {idlist}`, `{type} array name {idlist}` / `{type} name array name
  {idlist}`, and `{type} array ({dim}) name {idlist}` for a pointer to a
  multi-dimensional array) are modeled as given in the manual's
  "Variables" section; the exact interaction between this family of
  forms and the separate `{type} array {adefn}` bounded-array-with-
  initializer form (used when `array` is *not* immediately followed by
  `name`) is this grammar's own best-effort reconstruction from the
  given examples, since the manual does not give a single unified
  production for both.
- **Per-identifier initialization** (`own integer A,B=4, C=-1`, mixing
  initialized and uninitialized identifiers in one declaration, with
  `=` for an ordinary variable and `==` for a pointer/"name" variable)
  is modeled directly on the manual's own example; the separate,
  shared, repetition-count-and-star fill list used for bounded array
  initializers (e.g. `own integer array A(2:5) = 7(4)`) is modeled as
  its own construct, attached after an individual array's bound
  specification.
- **"Record Assignment" form 2 (`{record variable} "=0"`, zeroing a
  record) needs no dedicated grammar rule**: since `0` is an ordinary
  numeric constant, this is already covered by the general assignment
  form `{variable} "=" {expression}`.
- **Switch-vector labels, simple labels, and jump targets** follow
  section "Labels_and_Jumps" directly, including the `*` wildcard label
  (`LET(*):`) and labels usable before their point of definition.
- **"Procedure Parameters" (passing a procedure as a formal parameter,
  via a nested procedure heading like `routine R(integer X)`) and the
  "General Type Parameter" form (a bare, untyped `name` parameter) are
  both modeled as additional forms of `declaration`**, since both are
  only ever used inside a parameter list.
- **A predicate call and a condition-free routine/function call share
  one `reference` production.** The manual's grammar for a `{predicate
  call}` is simply a normal call; this grammar does not try to tell a
  predicate call apart from any other reference syntactically.
- **Appendix 2's "Sample Program Listing" is not used as an example
  input.** It is deliberately written to contain a long list of
  compiler-detected errors as a teaching exercise (per its own marginal
  error annotations), so it is not a valid IMP-77 program and would not
  usefully exercise this grammar as a positive test case.
- **Data precision prefixes `short`/`long`/`byte`** (section "Data
  Precision Specification", Appendix 3) are modeled as part of `type`;
  the `system` and `dynamic` declaration prefixes (Appendix 4's keyword
  list) are accepted as declaration prefixes, since they are mentioned
  only by name in the keyword list, with no description of their effect
  found in the sections read for this grammar.

Entry rule: `program`
