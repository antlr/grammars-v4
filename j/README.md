# J Grammar

[J](https://en.wikipedia.org/wiki/J_(programming_language)) is Ken Iverson
and Roger Hui's 1990 successor to APL: an array-oriented programming
language that keeps APL's terse, right-to-left, no-precedence evaluation
model but replaces APL's special symbol set with plain ASCII digraphs
(e.g. `+`, `-`, `i.`, `$`, `#`, `=.`/`=:`), making it typeable on an
ordinary keyboard.

## Source

[Jsoftware](https://www.jsoftware.com/), the company Iverson and Hui
founded to develop and maintain J.

## Specification

- [J Dictionary — contents](https://www.jsoftware.com/help/dictionary/contents.htm) —
  the formal reference: grammar, parts of speech, control structures, and
  the full primitive vocabulary.
- [J Dictionary — Vocabulary](https://www.jsoftware.com/help/dictionary/vocabul.htm) —
  the index of every primitive verb/adverb/conjunction symbol and what it
  means monadically and dyadically.
- [J for C Programmers](https://www.jsoftware.com/help/jforc/contents.htm) —
  a narrative introduction to J's syntax (nouns, verbs, adverbs,
  conjunctions, trains, explicit definition) aimed at programmers coming
  from a conventional language.

(The community wiki page usually cited as "NuVoc",
`https://code.jsoftware.com/wiki/NuVoc`, covers the same vocabulary but
returned HTTP 403 to automated fetches while writing this grammar, so the
jsoftware.com Dictionary/Vocabulary pages above are linked instead as the
verified equivalent.)

## Scope

J's real grammar is context-sensitive in a way a context-free ANTLR
grammar cannot fully capture: whether a bare name denotes a noun (an
array/value), a verb (function), an adverb, or a conjunction is resolved
by the interpreter from how that name was last assigned, not from its
spelling or position, and a run of verbs can form a "hook" (2 verbs) or
"fork" (3 verbs) whose meaning likewise depends on that resolution. This
grammar, like this repository's existing `apl` grammar for the same
reason, does not attempt to model J's part-of-speech/valence rules or
train (hook/fork) structure. Instead:

- Comments (`NB. ...` to end of line) and blank lines.
- Local (`=.`) and global (`=:`) assignment.
- Numeric literals: integers, decimals, scientific notation, J's
  underscore-prefixed negative numbers (`_5`) and the `_`/`__` infinity
  constants, extended-precision (`10x`) and rational (`1r3`) suffixes,
  and complex numbers (`3j4`).
- Character-string literals in single quotes, with `''` as the escaped
  quote.
- Strand (array) notation formed by juxtaposed literals, e.g. `1 2 3`.
- Monadic and dyadic application of primitive verbs/adverbs/conjunctions
  (`+ - * % # $ i. ,` etc.) and of user-defined names.
- Parenthesized sub-expressions, including verb trains written in
  parentheses (e.g. `(+/ % #)`).
- Explicit definition, both the keyword form (`verb define` / `adverb
  define` / `conjunction define` / `monad define` / `dyad define`,
  followed by a body and a closing `)` alone on its own line) and the
  older numeric-code form (`3 : 0` for a monad, `4 : 0` for a dyad, etc.).

Rather than enumerating J's hundreds of named primitives and operators
individually (as would be needed to give each its own token and correct
valence), every primitive verb/adverb/conjunction — and any combination
of them written with no intervening space, such as the insert adverb in
`+/` or composition in `-@+/` — is lexed generically as a single `VERBOP`
token: a maximal run of J's ASCII "symbol" punctuation characters
(`+ - * % ^ $ # , ; . : < > = ~ | ! ? [ ] { } " @ & `` / \`). An
`expression` is simply a non-empty sequence of such terms (numbers,
strings, names, operator tokens, or parenthesized sub-expressions); the
grammar accepts the token sequence without trying to assign it a
monadic/dyadic/train parse the way the J interpreter would at runtime.

Not covered: J's control-structure words (`if.`/`do.`/`end.`, `for.`,
`while.`, `select.`/`case.`, etc. — these would lex here as ordinary
names, since this grammar's generic approach does not special-case
control vocabulary beyond the explicit-definition keywords listed above),
scripts' `require`/`load`/`cocurrent` system vocabulary, locales/boxing
display, and the suite of "foreign" (`!:`-prefixed) verbs. The five
explicit-definition keywords (`verb`, `adverb`, `conjunction`, `monad`,
`dyad`) and `define` are reserved by this grammar wherever they appear,
so a program that uses one of those words as an ordinary variable or verb
name outside of an explicit-definition header falls outside this
grammar's scope.

Entry rule: `program`
