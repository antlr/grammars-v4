# NewtonScript Grammar

[NewtonScript](https://en.wikipedia.org/wiki/NewtonScript) is the
prototype-based, frame-oriented object scripting language Apple Computer,
Inc. created in 1993 for the Newton MessagePad PDA platform. Every
NewtonScript object is a frame (an unordered collection of named slots);
there are no classes, and objects inherit behavior and data directly from
other frames through `_proto` (prototype) and `_parent` (ownership) slots.
Functions are first-class `func` objects, and code communicates with
frames through NewtonScript's distinctive message-send operators (`:` and
`:?`).

## Source

[Apple Computer, Inc.](https://en.wikipedia.org/wiki/Apple_Newton) —
NewtonScript was part of the Newton Toolkit (NTK) development environment
for the Newton OS.

## Specification

[*The NewtonScript Programming Language*](https://web.archive.org/web/20150124193723/http://manuals.info.apple.com/MANUALS/1000/MA1508/en_US/NewtonScriptProgramLanguage.PDF)
(Apple Computer, Inc., 1996), archived by the Internet Archive Wayback
Machine from Apple's own `manuals.info.apple.com` developer-documentation
server. A copy is also mirrored at
[web.mit.edu](https://web.mit.edu/unna/development/documentation/NewtonScriptProgramLanguage.pdf).
An earlier, pre-release draft of the same reference, titled
*"The NewtonScript Programming Language, Alpha Draft 1.0"* (1993), is
mirrored on [Scribd](https://www.scribd.com/document/156405591/The-NewtonScript-Programming-Language-Alpha-Draft-1-0).

The full 1996 manual (284 pages) was downloaded and saved locally at
[`docs/NewtonScriptProgramLanguage1996.pdf`](docs/NewtonScriptProgramLanguage1996.pdf)
and used directly while building this grammar — chapters 1-4 (Overview;
Objects, Expressions, and Operators; Flow of Control; Functions and
Methods) were read in full for the literal syntax diagrams (symbol, string,
integer, real, array, frame, path expression, operator precedence table,
`local`/`constant`/`global` declarations, `if`/`for`/`foreach`/`loop`/
`while`/`repeat`/`break` iterators, `func`/`call ... with`/message-send
invocation forms).

## Notes

This grammar implements the "core" expression language described in
chapters 1 through 4 of the reference above:

* Literals: integers (decimal and `0x` hex), reals (with optional exponent),
  strings (with `\n`, `\t`, `\\`, `\"`, and `\u` Unicode escapes), bare and
  `|...|`-quoted symbols, `true`/`nil`, array literals (`[...]`, with an
  optional leading class-symbol tag), and frame literals (`{slot: value,
  ...}`).
* Prototype-based inheritance: `_proto` and `_parent` are ordinary frame
  slots in this grammar (as they are in the language itself — NewtonScript
  has no dedicated inheritance syntax beyond that).
* Function (`func`) literals, including the optional `native` keyword and
  typed (`int`/`array`) parameters, plus `global` function declarations,
  `call ... with (...)` invocation, and bare `functionName(...)` global
  calls.
* All four message-send forms: receiver `:`/`:?` message sends, `inherited`
  sends, and implicit-receiver (`self`) sends.
* Flow of control: `if`/`then`/`else`, `begin ... end` compound expressions,
  `for ... to ... by ... do`, `foreach [slot,] value [deeply] in ... {collect
  | do}`, `loop`, `while ... do`, `repeat ... until`, `break`, and `return`.
* `local` and `constant` declarations, assignment (`:=`), slot access (`.`),
  path-expression access (`.( )`), array indexing (`[ ]`), and the full
  arithmetic/relational/boolean/string/shift/`exists`/quote (`'`) operator
  set from the operator-precedence table in chapter 2.

Deliberately out of scope: NewtonScript's `try`/`onexception`/`throw`
exception-handling forms (chapter 3's "Exception Handling" section) and the
view-system/NTK-specific declaration syntaxes (appendix C and later
chapters covering built-in functions, soups, and the view system) are not
implemented — this grammar targets the core expression/statement language
itself, not the full Newton application framework built on top of it.
NewtonScript keywords are matched case-sensitively here (lower case), even
though the language itself is documented as case-insensitive for
identifiers.

Entry rule: `program`
