# Forth Grammar

[Forth](https://en.wikipedia.org/wiki/Forth_(programming_language)) is a
stack-based, postfix, extensible programming language created by Charles
Moore in the late 1960s/early 1970s. Programs are a flat sequence of
whitespace-separated "words" that operate on a data stack; new words are
defined with `: name ... ;`, and the language's control-flow structures
(`IF`/`ELSE`/`THEN`, `DO`/`LOOP`, `BEGIN`/`UNTIL`, etc.) are themselves
built from this same word stream rather than being a distinct, nested
statement syntax. Forth has long been used in embedded systems, boot
firmware (e.g. Open Firmware), and astronomical/instrument-control
software because of its tiny footprint and interactivity.

This grammar targets the classic ANS Forth / Forth-83 dialect, i.e. the
vocabulary and control structures standardized by ANS X3.215-1994 and
carried forward essentially unchanged into the modern ISO/ANS "Forth
2012" standard.

## Source

[Forth Interest Group (forth.com)](https://www.forth.com/forth/)

## Specification

[forth-standard.org](https://forth-standard.org/) — the maintained,
browsable home of the ANS Forth / Forth 2012 standard; see in particular
the [standard word set reference](https://forth-standard.org/standard/words)
for the core, control-flow, and double-number words this grammar is
modeled on.

## Notes

Forth's lexical structure is deliberately minimal: outside of comments
and string literals, every maximal run of non-whitespace characters is a
"word," and whether a given word is a number, a primitive, or a
user-defined call is in real Forth systems a dictionary lookup, not a
lexical distinction. Per this project's convention of not modeling an
entire standard vocabulary as grammar keywords, this grammar gives
dedicated lexer/parser treatment only to:

* colon definitions (`: name ... ;`)
* `IF`/`ELSE`/`THEN`
* `DO`/`LOOP`, `?DO`/`LOOP`, and `DO ... +LOOP`
* `BEGIN ... UNTIL`, `BEGIN ... AGAIN`, and `BEGIN ... WHILE ... REPEAT`
* `VARIABLE`, `CONSTANT`, `VALUE`, and `CREATE ... DOES>`
* `RECURSE`, `EXIT`, `LEAVE`, `IMMEDIATE`
* string literals: `." ..."`, `S" ..."`, `C" ..."`, and `.( ...)`
* numeric literals
* comments: `\ ...` to end of line, and `( ... )`

Every other word (`DUP`, `SWAP`, `+`, `@`, `!`, user-defined words, and
so on) is parsed generically as a call (the `wordCall` rule) rather than
being enumerated individually. Core words are matched case-insensitively
(e.g. `if`/`If`/`IF` are all accepted), matching real Forth systems'
case-insensitive dictionary lookup.

Two scope limitations worth noting: Forth's `BASE` variable can change
how numeric literals are interpreted (e.g. hexadecimal), but this
grammar always parses `NUMBER` as a plain decimal-looking literal and
does not track `BASE` or implement radix prefixes such as `$` or `0x`.
Also, this grammar does not attempt to distinguish compile-time-only
words (e.g. words that would only be legal in interpret state, or vice
versa); any accepted statement form is allowed in any position.

Entry rule: `program`
