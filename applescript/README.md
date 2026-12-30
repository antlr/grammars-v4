# AppleScript Grammar

[AppleScript](https://en.wikipedia.org/wiki/AppleScript) is Apple's
English-like scripting language, introduced in 1993, used to automate the
Mac OS / macOS Finder and scriptable applications (`tell application "..."
to ...`). It favors natural-language-style syntax over symbolic operators
(e.g. `is greater than` instead of `>`, `set x to 5` instead of `x = 5`).

## Source

[Apple](https://www.apple.com/) (AppleScript is an Apple technology;
Script Editor.app is its standard macOS editor/runner, see
[the Script Editor User Guide](https://support.apple.com/guide/script-editor/welcome/mac))

## Specification

[AppleScript Language Guide](https://developer.apple.com/library/archive/documentation/AppleScript/Conceptual/AppleScriptLangGuide/introduction/ASLR_intro.html)
(Apple's archived but still-published official language reference, covering
syntax, control structures, handlers, classes and operators)

## Notes

AppleScript's full grammar is effectively open-ended: each scriptable
application contributes its own vocabulary of nouns and verbs via an
AppleScript dictionary (`.sdef`), so "every AppleScript program" cannot be
parsed by one fixed, application-agnostic grammar. This grammar instead
covers the stable, application-independent *core language* that every
AppleScript script is built from:

* Comments: `--` to end of line and `(* ... *)` block comments (this
  grammar's block comments do not nest, unlike real AppleScript's).
* Variables: `set x to <expression>`, `global x, y`.
* `tell` blocks, both block form (`tell application "Finder" ... end tell`)
  and single-line form (`tell application "Finder" to activate`).
* Conditionals: `if ... then ... else if ... then ... else ... end if`, and
  the single-line `if ... then <statement>` form, with an optional trailing
  `else <statement>`.
* The `repeat` family: bare `repeat ... end repeat`, `repeat <n> times`,
  `repeat while`, `repeat until`, `repeat with x from a to b [by step]`, and
  `exit repeat`.
* Handlers: `on name(params) ... end name` and `to name(params) ... end
  name`, with `return` and parenthesized calls (`name(arg1, arg2)`).
* List literals (`{1, 2, 3}`) and record literals (`{name:"Tom", age:42}`),
  including nesting.
* Arithmetic (`+ - * / div mod`), string concatenation (`&`), boolean
  operators (`and`, `or`, `not`), and both symbolic (`=`, `<`, `>`, `<=`,
  `>=`, `<>`) and English-word comparisons (`is equal to`, `is not equal
  to`, `is greater than`, `is less than`, `is greater than or equal to`,
  `is less than or equal to`, `contains`, `does not contain`, `starts
  with`, `ends with`).
* A handful of common application-independent commands often seen outside
  of any `tell` block: `display dialog` (with `with title`, `with icon`,
  `default answer`, `default button` and `buttons {...}` options),
  `display notification`, `say`, `beep`, and `log`.

Deliberately out of scope: application dictionaries and the vocabulary they
add (so statements like `make new document`, `every window`, or `close
saving no` are not recognized unless they happen to parse as a plain
handler call or comparison); object-specifier/chunk expressions (`item 1 of
myList`, `word 2 of someText`); `try`/`on error` blocks; `considering`/
`ignoring` blocks; AppleScriptObjC; and script objects (`script ... end
script`). Identifiers and keywords are matched case-sensitively, whereas
real AppleScript keywords are case-insensitive; scripts are expected to use
the conventional lowercase keyword spelling shown in Apple's own examples.

Entry rule: `program`
