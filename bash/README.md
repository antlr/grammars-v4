# Bash Grammar

[Bash](https://en.wikipedia.org/wiki/Bash_(Unix_shell)) (the "Bourne Again
SHell") is the default command-line shell and scripting language on most
Linux distributions and historically on macOS; it is a superset of the POSIX
shell command language with a large set of its own extensions.

## Source

[GNU Bash](https://www.gnu.org/software/bash/)

## Specification

* [GNU Bash Reference Manual](https://www.gnu.org/software/bash/manual/bash.html)
* [POSIX Shell Command Language (IEEE Std 1003.1-2017 / Open Group Base
  Specifications), Chapter 2](https://pubs.opengroup.org/onlinepubs/9699919799/utilities/V3_chap02.html)

## Notes

The `gnu.org` domain (both the Source link and the GNU Bash Reference
Manual link above) could not be reached from the environment this grammar
was written in — every request timed out at the TCP level, the same
behavior noted in `sed/README.md` and `modula3/README.md` for the same
domain — so this grammar was checked against the POSIX Shell Command
Language reference above instead, which the GNU manual is a superset of.
A future contributor with working access to `gnu.org` is encouraged to
confirm the Bash-specific manual link still resolves for them.

Full Bash parsing is notoriously context-sensitive (word splitting, quote
removal, parameter/command/arithmetic expansion, and here-document bodies
all interact with each other and with runtime shell state), so this grammar
deliberately covers a solid, useful **subset** of real-world script syntax
rather than attempting full POSIX/Bash-grammar completeness.

### Supported

* Comments (`# ...`) and line continuations (`\` followed by a newline).
* Simple commands with arguments, e.g. `echo "Hello, world!"`.
* Variable assignment, e.g. `NAME=world`, including as a command prefix
  (`FOO=bar cmd`).
* Variable/parameter expansion: `$VAR`, `${VAR}`, and the special
  parameters (`$1`, `$@`, `$#`, `$?`, `$$`, `$!`, `$_`, `$-`).
* Command substitution: `` `cmd` `` and `$(cmd)`.
* Arithmetic expansion: `$((expr))`.
* Single-quoted (`'...'`), double-quoted (`"..."`), and ANSI-C-quoted
  (`$'...'`) strings.
* Pipelines (`|`), lists (`&&`, `||`, `;`, `&`), and pipeline negation
  (`!`).
* Redirections: `<`, `>`, `>>`, `<&`, `>&`, `<>`, `>|`, and their
  file-descriptor-prefixed forms (`2>file`, `2>&1`, ...).
* `if`/`then`/`elif`/`else`/`fi`.
* `for name in word...; do ... done` and `while`/`until ... do ... done`
  loops.
* `case ... in pattern|pattern) ... ;; esac`, including multiple patterns
  per branch.
* Function definitions, both `name() { ... }` and `function name { ... }`
  forms.
* Brace groups (`{ ... }`) and subshells (`( ... )`).

### Deliberately out of scope

* **Here-documents** (`<<`, `<<-`) and here-strings (`<<<`): their bodies
  are not line-oriented in the same way as the rest of the grammar, so
  they are not modeled; scripts using them are not expected to parse.
* **Nested** expansions of the same kind, e.g. `$(cmd $(other))` or
  `${outer${inner}}`. Each of `$(...)`, `$((...))`, `` `...` `` and
  `${...}` is lexed as a single token up to its first unescaped matching
  delimiter, rather than being recursively re-lexed/parsed, so nesting the
  same delimiter inside itself is not supported. A single level of a
  *different* expansion type inside another (e.g. `${X:-$Y}`) is fine
  since it's inside the same opaque token.
* Arrays, associative arrays, and `[[ ... ]]` extended test syntax (these
  are parsed as ordinary command words, not with dedicated structure).
* `select` loops, `coproc`, process substitution (`<(...)`/`>(...)`), and
  the full POSIX parameter-expansion operator grammar (`${VAR:-default}`
  etc. are accepted as opaque text inside `${...}`, not parsed into their
  sub-parts).
* Full shell word-splitting/quote-removal/globbing semantics — this is a
  syntactic grammar, not an interpreter; it does not evaluate expansions.

Entry rule: `program`
