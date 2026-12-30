# REBOL Grammar

[REBOL](https://en.wikipedia.org/wiki/REBOL) ("Relative Expression-Based
Object Language") is a homoiconic, dialect-oriented scripting language
designed by Carl Sassenrath and first released in 1997. Code and data share
the same block/word syntax, which lets REBOL programs define small
domain-specific "dialects" (e.g. the PARSE and VID dialects) simply by
writing ordinary blocks that a function interprets on its own terms.

## Source

[REBOL.com](https://www.rebol.com/), the language's official site, published
by REBOL Technologies.

## Specification

[REBOL/Core User's Guide, Chapter 1 - Introduction](https://www.rebol.com/docs/core23/rebolcore-1.html),
part of the official REBOL/Core documentation linked from
[rebol.com](https://www.rebol.com/). The User's Guide's later chapters
("Lexical Values", "Blocks", "Functions", "Looping", "Control") describe the
specific syntax this grammar covers.

## Notes

This grammar covers REBOL's core *value* syntax: the lexical forms that make
up every REBOL script, independent of any particular dialect built on top of
them. Concretely, it handles:

* blocks (`[ ... ]`) and parens (`( ... )`), nested arbitrarily;
* the word forms: plain words (`foo`, `+`, `<`, `<=`), set-words (`foo:`),
  get-words (`:foo`), lit-words (`'foo`), paths (`a/b/c`, `append/only`),
  and standalone refinements (`/only`);
* the common literal datatypes: string! (`"..."`, with `^`-escapes), the
  brace/multi-line string form (`{ ... }`, which nests), char! (`#"a"`),
  binary! (`#{DEADBEEF}`), tag! (`<html>`), url! (restricted to a handful of
  common schemes: `http`, `https`, `ftp`, `ftps`, `mailto`, `file`, `tel`,
  `rebol`, `ssh`, `git`), email!, money! (`$19.99`), pair! (`100x200`),
  tuple! (`1.2.3`, including dotted IP-address forms), date! (`1-Jan-2000`),
  time! (`12:30:05.5`), decimal! (including exponent form), integer!,
  issue! (`#123`, `#red-card`), and file! (`%name.ext`); and
* `;`-to-end-of-line comments.

Because REBOL treats function/control-word calls as ordinary values rather
than special syntax, `func`/`function` definitions and control words such as
`if`, `either`, `while`, `repeat`, and `foreach` are *not* given dedicated
parser rules here -- they parse naturally as a word followed by one or more
block/paren/literal arguments, exactly as REBOL itself treats them. The
grammar's entry rule, `script`, is simply a flat sequence of such values.

Deliberately out of scope: this grammar does not model the PARSE dialect's
grammar (rule words like `some`, `any`, `thru`, `to`, `end` parse as plain
words/blocks, with no PARSE-specific structure enforced) or the VID
(View/user-interface) dialect's layout syntax, since both are, at the
syntax level, ordinary blocks of words and values -- accurately reflecting
how REBOL itself defers their interpretation to the `parse` and `layout`
functions rather than to the reader's grammar. It also does not attempt
every exotic literal REBOL defines (e.g. no dedicated handling for
hyphenated/parenthesized tuple! modulo forms beyond simple dotted number
sequences, and url! schemes are limited to a fixed common list so that
ordinary set-words like `file:` are not misread as urls).

Entry rule: `script`
