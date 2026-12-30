# KornShell (ksh) Grammar

[KornShell](https://en.wikipedia.org/wiki/KornShell) (`ksh`) is a Unix
command-line shell and scripting language designed by David Korn at Bell
Labs and first released in 1983. It extends the Bourne shell with
interactive and programming features (command history, `typeset`-based
variable attributes and arrays, the `[[ ... ]]` extended test command, the
`((...))` arithmetic command, and the `select` menu loop, among others) and
is a major influence on, and largely a superset of, the POSIX shell command
language. ksh93 remains widely deployed, notably as `/bin/sh` or an
available shell on many commercial Unix systems.

## Source

* [kornshell.com](http://www.kornshell.com/) — the project home page
* [ksh93 on GitHub](https://github.com/ksh93/ksh) — the active upstream
  source repository for the AT&T/ksh93 implementation

## Specification

* [KornShell Documentation](https://www.kornshell.com/doc/) — official
  documentation index (FAQ, the ksh93 feature summary, and further
  references)
* [POSIX Shell Command Language (IEEE Std 1003.1-2017 / Open Group Base
  Specifications), Chapter 2](https://pubs.opengroup.org/onlinepubs/9699919799/utilities/V3_chap02.html) —
  ksh93 is a superset of this language, and it covers the syntax this
  grammar shares with POSIX/Bourne-family shells

## Relationship to the `bash` grammar

This repository also has a [`bash`](../bash) grammar for a subset of
GNU Bash/POSIX shell syntax. `ksh` and `bash` share almost all of their core
POSIX shell syntax (simple commands, pipelines, lists, `if`/`for`/
`while`/`until`/`case`, redirections, quoting, and the common expansions),
and this grammar reuses that sibling grammar's lexer/parser structure and
"capture compound/expansion syntax as a single opaque token" approach
almost unchanged for that shared core.

It differs from `bash` in scope as follows:

* **Adds `select name in word...; do ... done`** (the `selectClause` rule).
  ksh originated `select`; the `bash` grammar deliberately leaves it out.
* **Adds the `((...))` arithmetic command** (the `arithCommand` rule, token
  `ARITH_CMD`), e.g. `((i = i + 1))` or `if ((n > 0)); then ...`. This is
  distinct from the `$((...))` arithmetic *expansion* that both grammars
  already support as an opaque `DOLLAR_ARITH` token inside a word.
* **Adds the `[[ ... ]]` extended test command** (the `extendedTest` rule,
  token `EXT_TEST`), e.g. `[[ -f $file && -n $x ]]`. Like the expansion
  tokens, the whole `[[ ... ]]` construct is lexed as one opaque token (see
  Notes below) rather than parsing its operator grammar (`==`, `!=`,
  pattern matching, `&&`/`||` inside the brackets, etc.).
* **Documents `typeset`/`integer`/`float`/`print`/etc. as ordinary
  commands.** ksh's variable-attribute builtins (`typeset -i`, `typeset
  -r`, `integer`, and so on) are not reserved words in this grammar (or in
  real ksh); they parse as a plain `simpleCommand`, exactly like any other
  command name. This is the same approach `bash` already takes for its own
  builtins, so no grammar changes were needed to "support" `typeset` beyond
  making sure it is not accidentally lexed as a keyword.
* **`function name { ... }`** (without parentheses) is already present in
  both grammars' `functionDef` rule, since `bash` borrowed this form from
  ksh; it is listed here only because the task that produced this grammar
  specifically asked about it.

Both grammars deliberately omit arrays/associative arrays, here-documents,
process substitution, and the full parameter-expansion operator grammar;
see "Deliberately out of scope" below for the ksh-specific list.

## Notes

Full ksh parsing is, like bash, highly context-sensitive (word splitting,
quote removal, parameter/command/arithmetic expansion, and alias expansion
all interact with runtime shell state), so this grammar covers a solid,
useful **subset** of real-world ksh script syntax rather than attempting
full completeness.

### Supported

* Comments (`# ...`) and line continuations (`\` followed by a newline).
* Simple commands with arguments, e.g. `print "Hello, world!"`.
* Variable assignment, e.g. `NAME=world`, including as a command prefix
  (`FOO=bar cmd`), and ksh declaration builtins as ordinary commands
  (`typeset -i n=0`, `integer n=0`, `float x`, etc).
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
* `for name in word...; do ... done`, `select name in word...; do ... done`,
  and `while`/`until ... do ... done` loops.
* `case ... in pattern|pattern) ... ;; esac`, including multiple patterns
  per branch.
* Function definitions, both `name() { ... }` and `function name { ... }`
  (with or without trailing `()`) forms.
* Brace groups (`{ ... }`) and subshells (`( ... )`).
* The `((...))` arithmetic command and the `[[ ... ]]` extended test
  command, each captured as a single opaque token (see below).

### Deliberately out of scope

* **Here-documents** (`<<`, `<<-`) and here-strings (`<<<`): their bodies
  are not line-oriented in the same way as the rest of the grammar, so
  they are not modeled; scripts using them are not expected to parse.
* **Nested** expansions/constructs of the same kind, e.g.
  `$(cmd $(other))`, `${outer${inner}}`, or `((a + ((b))))`. Each of
  `$(...)`, `$((...))`, `` `...` ``, `${...}`, `((...))`, and `[[...]]` is
  lexed as a single token up to its first unescaped matching closing
  delimiter, rather than being recursively re-lexed/parsed, so nesting the
  same delimiter inside itself is not supported. A single level of a
  *different* construct inside another (e.g. `${X:-$Y}` or
  `[[ -n $(cmd) ]]`) is fine since it is inside the same opaque token. As a
  consequence, a bare nested subshell written with no space, `((cmd))`, is
  always lexed as the `((...))` arithmetic command rather than two nested
  `(` `(cmd)` `)` subshells — write `( (cmd) )` with a space if a nested
  subshell is intended; real ksh/bash resolve this the same way by a
  similar heuristic.
* The full `[[ ... ]]` extended-test operator grammar (`==`, `!=`, `=~`,
  pattern matching, unary file-test operators, and `&&`/`||`/`!` *inside*
  the brackets) and the full `((...))` arithmetic-expression grammar
  (operator precedence, C-style operators, etc.) are not parsed into their
  sub-parts; both are accepted as opaque text between their delimiters.
* Arrays and associative arrays (`typeset -A`, `arr[0]=x`, `${arr[@]}`):
  parsed, if at all, as ordinary command words, not with dedicated
  structure.
* `coproc`, process substitution (`<(...)`/`>(...)`), and the full POSIX
  parameter-expansion operator grammar (`${VAR:-default}` etc. are
  accepted as opaque text inside `${...}`, not parsed into their
  sub-parts).
* Full shell word-splitting/quote-removal/globbing/alias-expansion
  semantics — this is a syntactic grammar, not an interpreter; it does not
  evaluate expansions.

Entry rule: `program`
