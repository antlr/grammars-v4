# Harvard PPL Grammar

**PPL** ("Polymorphic Programming Language") was an interpretive,
APL-influenced programming language and interactive environment designed
and implemented by Thomas Standish and Edward Taft on a DEC PDP-10 at
Harvard University between 1969 and 1971. It was used at Harvard from
1971 to 1983 as the principal undergraduate teaching language for
programming language concepts, and was later reimplemented on the
PDP-11/45. It is not related to any other, later system also called
"PPL".

## Source

https://github.com/PDP-10/harvard-ppl

## Specification

[*PPL User's Manual*](https://github.com/PDP-10/harvard-ppl/raw/master/Taft_Standish-PPL_Users_Manual-1974.pdf),
Edward A. Taft and Thomas A. Standish, Technical Report 21-74, Center for
Research in Computing Technology, Harvard University, September 5, 1974
(Fourth Edition). This is a scanned document with an OCR text layer (an
Adobe Acrobat "Paper Capture" pass); the OCR is frequently garbled on a
character level (e.g. "Dntn" for "Data", operator glyphs rendered as
stray letters), so this grammar was built by cross-checking the OCR
text's wording against its surrounding context and the document's own
worked examples, rather than trusting single characters in isolation.
Appendix G of the manual ("The Syntax of PPL") gives a formal BNF grammar
of PPL "which was used to generate its parser tables," and is the
primary basis for this grammar's `PPLParser.g4`.

## Notes

PPL is fundamentally an interactive, line-at-a-time system: a user types
direct statements for immediate execution, or composes a function
definition one numbered statement at a time, with PPL itself supplying
each statement's number as it is entered. This grammar targets the
concrete textual form PPL itself displays for a stored function (via its
"?" command) and that is used throughout the manual's own worked
examples - a header line, one `[n] statement` line per stored statement,
and a final `[n] $` line closing the definition - since that is the only
complete, concrete textual shape for a function definition given
anywhere in the manual. See `functionDefinition` in `PPLParser.g4`.

Specific decisions and simplifications, each tied to something the
manual itself documents or a limitation of a static, regular lexer:

- **The assignment operator is written `_` (underscore), not PPL's own
  left-arrow.** Section 2.5 of the manual explicitly documents both
  renderings: "Assignment is performed by the ← operator (left-arrow on
  most terminals, but underline on some)." Since PPL identifiers may
  contain only letters, digits, and periods (never underscore, per the
  same section), using `_` for assignment introduces no ambiguity, and
  is the only rendering of the two that exists in ordinary modern text.
- **The power operator is written `^` (caret).** Its glyph is illegible
  in the scanned manual's operator-precedence table (rendered as a
  stray lowercase "t"), but context (an APL-influenced, PDP-10-era
  language) and the well-known historical ASCII-1963 placement of
  up-arrow at the code point caret occupies today make `^` the most
  likely real character - the same reasoning this repository's `ecl`
  and `macro10` grammars apply to their own scanned 1970s manuals'
  illegible up-arrow-like glyphs.
- **Operator precedence** follows section 6.2's table directly (loosest
  to tightest): assignment `_` (right-associative) < logical `&`/`!` <
  comparisons `= < <= > >= #` < binary `+`/`-` < `*`/`/` < `^` (power,
  right-associative) < unary `+`/`-` (tightest). The unary `-` operator
  is also PPL's Boolean "not" (section 2.6); this grammar does not
  distinguish the two uses syntactically, since the manual itself says
  the distinction is made by the runtime type of the operand, not by
  syntax.
- **Appendix G's `<for-prefix>` is modeled as `FOR`-keyword-optional**,
  matching its own BNF (`<for-prefix> ::= FOR <for-list> | <for-list>`).
  No example of the keyword actually being omitted was found elsewhere
  in the manual, but the appendix's own grammar states it plainly.
- **Appendix G's alternate spellings for `DO`, `ELSE`, and the `IF`
  prefix are all supported**: `DO` may be written as a lone `;`, `ELSE`
  may be written `::`, and `IF expr THEN` may be written `expr =>`
  instead - all per Appendix G's BNF (`<do> ::= DO | ;`, `<els> ::= ELSE
  | ::`, `<if-prefix> ::= IF <expression> THEN | <expression> =>`).
- **The `<form>`/`<form-1>` duplication in `PPLParser.g4` is copied
  directly from Appendix G**, which the manual says exists only to
  avoid the "dangling ELSE" ambiguity and has no other significance.
- **Octal literals** (introduced by a leading `%`, per the manual's
  index entry "introducing octal number") are supported as a general
  `atom`, but PPL's other use of `%` - prefixing a *relocatable line
  number* in a `GOTO` target (section 3.2) - is not distinguished from
  this syntactically; both are simply `PERCENT NUMBER`, and which
  meaning applies is a semantic question this grammar does not resolve.
- **A single character after a quote is a `CHAR` literal** (section
  2.6); this grammar does not attempt to special-case a literal single
  quote character written this way (`''`), since no such example was
  found in the manual.
- **Identifiers are approximated as `letter (letter | digit | '.')*`.**
  The manual additionally requires that an identifier not end with a
  period and contain no two adjacent periods (section 2.5); this
  grammar does not enforce either restriction.
- **Comments** (introduced by three periods, section 3.6) are skipped
  by the lexer to the end of the line, exactly matching the manual's
  own stated rule and its own caveat that a period immediately
  following a digit is read as a decimal point instead, not as the
  start of a comment.
- **Continuation lines** (section 3.7, the Line-Feed key as opposed to
  the statement-ending Return key) are not modeled. The distinction is
  between two different control characters that a real terminal sends,
  which does not survive into an ordinary modern text file as two
  distinguishable kinds of line break, so every line break here is
  treated as ending a statement.
- **PPL's extensibility features are out of scope**: user-defined
  operators and their precedence/associativity (section 6.1-6.2),
  user-defined data types (section 6.5), `EXECUTE` (section 7.5),
  non-copy assignment and call-by-reference/value distinctions (section
  7.3), and the interactive debugging/text-editing commands (sections
  4, 7.1) are documented runtime or interactive-session behavior, not
  additional concrete syntax beyond what this grammar already covers,
  with the exception of the user-defined-operator-declaration syntax
  itself, which this grammar does not attempt to parse.

Entry rule: `program`
