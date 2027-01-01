# sed Grammar

[sed](https://en.wikipedia.org/wiki/Sed) (stream editor) is a non-interactive
text-processing utility that applies a script of editing commands line by
line to its input, originally written for Unix in 1974 and standardized by
POSIX. It is one of the classic small Unix text-processing tools, alongside
`awk` and `grep`.

## Source

[GNU sed](https://ftp.gnu.org/gnu/sed/), the sed implementation found on most
Linux systems, maintained as part of the GNU Project. (The project's
`savannah.gnu.org` page returns an HTTP 502 from this environment, so this
links to the GNU FTP release directory instead.)

## Specification

* [POSIX.1-2017 `sed` utility specification](https://pubs.opengroup.org/onlinepubs/9699919799/utilities/sed.html)
  (The Open Group Base Specifications, Issue 7) — the primary reference this
  grammar targets.
* [GNU `sed(1)` man page](https://man7.org/linux/man-pages/man1/sed.1.html) —
  reference for the GNU extensions this grammar also accepts (see Notes).

## Notes

This grammar targets **POSIX sed**, extended with a handful of widely-used
**GNU sed** extensions:

* GNU step addresses: `first~step` (e.g. `0~3d`)
* GNU range-end shorthands: `addr1,+N` and `addr1,~N`
* The GNU `T` command (branch if *no* substitution has been made since the
  last input line was read or branch taken) and `Q` (quit without printing,
  optionally with an exit code, e.g. `Q7`)
* The GNU `e` command (execute a shell command) and the `z`/`F`/`R`/`W`
  commands
* The `I`/`M` address-regex flags (case-insensitive / multi-line) and the
  `i`/`m`/`e` substitution flags

The full GNU sed texinfo manual (`https://www.gnu.org/software/sed/manual/sed.html`)
could not be reached from the environment this grammar was written in — every
request to `gnu.org` was refused at the TCP level — so the man page above
(which documents the same GNU-specific commands and flags) was used and
verified reachable instead. A future contributor with working access to
`gnu.org` is encouraged to swap in the full manual link if it resolves for
them.

Known scope limitations, to keep the grammar tractable:

* The delimiter for the `s///` (substitute) and `y///` (transliterate)
  commands is fixed to `/`. Real sed lets the character immediately after
  `s`/`y` be *any* character (e.g. `s|/usr|/opt|`), which requires
  delimiter-sensitive lexing; this grammar does not implement that, and
  scripts using a non-`/` delimiter will not parse.
- Only a single `!` address negation is supported per command (POSIX
  behavior); GNU sed's acceptance of several consecutive `!` characters is
  not implemented.
* `a`/`i`/`c` text bodies are accepted in both the classic POSIX form
  (`a\` followed by a newline and the text, with `\`-continued lines) and
  the GNU one-line form (`a text`), but the grammar does not strip the
  conventional leading backslash/whitespace from the text the way a real
  sed implementation would — it is kept as literal token text, since this
  grammar only parses structure and does not evaluate scripts.
* Regular expression bodies (inside `/regex/` addresses and the `s///`
  pattern) are captured as opaque text, not parsed as a nested regex
  grammar — sed supports several different regex flavors (BRE by default,
  ERE with GNU `-E`), which is out of scope here.

Entry rule: `program`
