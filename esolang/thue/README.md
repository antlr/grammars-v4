# Thue Grammar

[Thue](https://esolangs.org/wiki/Thue) is an esoteric programming language
invented by John Colagioia. A Thue program is a list of nondeterministic
string-rewriting rules (based on semi-Thue grammars) of the form
`<original>::=<substitution>`, followed by an initial state string. The
interpreter repeatedly finds a rule whose original string occurs as a
substring of the current state and replaces that occurrence with the rule's
substitution, until no rule applies.

## Source

https://esolangs.org/wiki/Thue

## Specification

https://esolangs.org/wiki/Thue

Thue has no separate, independently-hosted specification document; the
esolangs.org wiki page above is the only primary description of the
language's syntax and semantics, and is used here as the authoritative
reference. The page's own "Criticisms" section notes that even the original
reference implementation disagrees with the page's prose description on some
points (see Notes below).

## Notes

- A program is a (possibly empty) list of rules, one per line, each of the
  form `<original>::=<substitution>`, terminated by a line in which both
  sides of `::=` are empty or consist only of whitespace. Whatever follows
  that terminator line, to the end of the file, is the initial state string,
  which may itself span multiple lines.
- A rule's substitution half may be empty, meaning the matched substring is
  deleted. This is the canonical deletion-rule form and is exercised by
  `examples/empty-substitution.thue`.
- The wiki page's "Input and output" section documents two further forms as
  part of the base language (not flagged there as an extension or a
  variant-only feature of some specific interpreter):
  - Output: `<original>::=~<text>`, where triggering the rule deletes the
    matched substring and sends `<text>` to the output stream.
  - Input: `<original>::=:::`, where triggering the rule replaces the match
    with one line read from the input stream.
  This grammar does not give `~` or `:::` dedicated lexer tokens or parser
  rules; both are accepted purely as ordinary substitution text, since the
  page itself records that the reference implementation treats them as
  special rule forms while its own spec prose treats them as plain symbols
  that trigger implicit rules — the two descriptions disagree, and parsing
  them as generic text is the only treatment consistent with both. A reader
  who wants input/output semantics should look for a substitution that is
  exactly `:::`, or that begins with `~`, at a later (interpretation) stage
  rather than in the grammar itself. `examples/hello-world.thue` and
  `examples/truth-machine.thue` exercise these forms; both are the page's
  own published examples, reproduced verbatim.
- Excluded as out of scope: any third-party interpreter's nonstandard
  extensions beyond what the page's own "Rules" and "Input and output"
  sections document; this grammar targets only the canonical
  rule/terminator/initial-state structure described above, plus the `~` and
  `:::` forms that the page itself presents as part of the base language.
- No comment syntax is documented for Thue, so none is implemented.

Entry rule: `program`
