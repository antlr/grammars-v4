# K Grammar

[K](https://en.wikipedia.org/wiki/K_(programming_language)) is Arthur Whitney's
terse, ASCII-based array-processing language, first released around 1993 as a
commercial successor to APL and a sibling of Ken Iverson's J. K is the
language underlying Kx Systems' `kdb+` database (via the "q" language, a
syntactic layer over K), and is also the ancestor of several later
descendants (K4, K6, K7/Shakti).

## Source

[Kx Systems](https://kx.com/) (now part of KX), the company Arthur Whitney
founded to develop and commercialize K and kdb+.

## Specification

K has no single authoritative, vendor-neutral specification -- it is
fragmented across incompatible dialects and versions maintained by
different vendors over three decades. This grammar was written and
checked against the following documents, all saved locally under
[`docs/`](docs/) in this directory:

- [K Reference Manual](docs/K3_Reference_Manual.pdf) (also available at
  <https://archive.org/download/kmanuals/kreflite.pdf>, part of the
  [`kmanuals`](https://archive.org/details/kmanuals) archive.org item) --
  Kx Systems' own 1998 reference manual, covering the K3 dialect: grammar,
  verbs, adverbs, and the full primitive vocabulary.
- [oK Manual](docs/oK_Manual.md) (also available at
  <https://github.com/JohnEarnest/ok/blob/gh-pages/docs/Manual.md>) -- the
  manual for John Earnest's open-source `oK` implementation, which targets
  K6 ("the still-evolving bleeding edge version of the K programming
  language" per the manual itself); used here mainly to cross-check nouns,
  verbs, adverbs, and lambda ("dfn") syntax against a dialect newer than K3.
- [k tutorial](docs/k_tutorial.html) (also available at
  <https://cs.nyu.edu/~shasha/papers/ktut.html>), by Stevan Apter, Fintan
  Quill, and Dennis Shasha -- a tutorial for Shakti's `k` (k7-derived),
  used here for worked examples of dictionaries, adverbs, and the `$[...]`
  conditional form.

## Scope

This grammar targets the syntax common across K's 1990s-2000s dialects (K2
through K6/early Shakti) -- i.e. the core language described above -- not
any one vendor's exact current release, and not the `q` language layered
on top of kdb+ (which has its own, much larger, keyword-based vocabulary
and deserves its own grammar).

Like this repository's existing `apl` and `j` grammars for the closely
related APL and J languages, this grammar does not attempt to resolve K's
context-sensitive parsing rules:

- Whether a bare name denotes a noun (value), verb (function), adverb, or
  conjunction is resolved by the interpreter from how it was last
  assigned, not from its spelling; this grammar does not model that
  resolution, nor K's precedence-free, strictly right-to-left evaluation
  order -- both are semantic, not syntactic, concerns. An expression is
  simply modeled as a flat, non-empty sequence of terms.
- K's single-character primitive verbs/adverbs (`+ - * % ! # @ , < > = ~
  ? ^ | & ' / \` etc., and combinations such as `+/`, `-':`, `+\:`) are
  lexed generically as a single token per maximal run of "symbol"
  punctuation, rather than enumerating every named primitive and its
  monadic/dyadic valence individually.
- Dictionaries have no dedicated literal syntax in K: a dictionary is
  simply the dyadic application of `!` between a key list and a value
  list (e.g. `` `a`b`c!1 2 3 ``), which this grammar already accepts as
  ordinary verb application.
- A comment runs from `/` to end of line. Because `/` is also the
  over/each adverb, this grammar resolves the ambiguity the same way most
  K source in practice avoids it: a `/` directly against a preceding
  primitive symbol with no space (e.g. the `+/` in `+/1 2 3`) is absorbed
  into that symbol's token, while any other `/` starts a comment to end
  of line. Consequently a `/` (or `\`) adverb suffixed directly onto a
  *name* with no space (e.g. `f/x`) is lexed as a comment rather than an
  adverb; real K style almost always attaches such adverbs to a primitive
  symbol or a parenthesized expression instead (e.g. `(f/)x`), which this
  grammar handles correctly.
- Negative-number literals (`-5`) and the dyadic `-` (subtract) verb are
  genuinely ambiguous in K's own lexical grammar without whitespace to
  disambiguate; this grammar follows real K practice: a `-` immediately
  followed by a digit with no space forms a negative-number literal, so
  `x-5` lexes as the two-element strand `(x; -5)`, not a subtraction.
- `0N`/`0n` (null) and `0w`/`-0w` (infinity) atoms are not special-cased;
  they lex as an ordinary number (`0`) immediately followed by an
  ordinary name (`N`/`n`/`w`), which parses but does not treat them as a
  single atom.
- K's system commands (`\l`, `\v`, `\w`, ...) and its `.`/`@` "amend at
  depth" forms are out of scope; this grammar covers assignment (`:` and
  `::`), lambda/function definition (`{...}` with either implicit `x`/
  `y`/`z` parameters or an explicit `[params]` list), application,
  list/vector literals (including strands and parenthesized lists),
  dictionaries (via `!`), generic primitive verb/adverb usage, and
  comments.

Entry rule: `program`
