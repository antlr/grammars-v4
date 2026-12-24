# Tidal Grammar

[TidalCycles](https://tidalcycles.org/) ("Tidal") is a Haskell-embedded
domain-specific language for live-coding musical patterns. Tidal programs are
ordinary Haskell, so grammar-ing all of Tidal would really mean grammar-ing
Haskell plus a library's worth of combinators -- not a useful target for a
standalone ANTLR grammar. What Tidal contributes that *is* its own
self-contained little language is **mini-notation**: the string-based pattern
syntax written inside double-quoted strings like `d1 $ sound "bd sn [hh hh]
~"`. This grammar covers mini-notation itself, i.e. the content of one such
string, not the surrounding Haskell.

## Source

https://tidalcycles.org/

## Specification

https://tidalcycles.org/docs/reference/mini_notation/ -- the official
reference for mini-notation syntax. There is no published formal BNF/EBNF
grammar for mini-notation (checked, including in
[Strudel](https://strudel.cc/learn/mini-notation/)'s docs for the same
notation, which also has none); the reference page documents each construct
with prose and worked examples, which is what this grammar transcribes.

## Notes

- **Scope: mini-notation only.** This grammar's entry rule is `pattern`, a
  single mini-notation sequence -- the string content you would normally see
  between double quotes in a `.tidal`/Haskell source file. The example
  files contain bare mini-notation (e.g. `bd sn [hh hh] ~`), not full Tidal
  programs.
- **Covered constructs**, all from the reference page: rests (`~`); plain
  whitespace-separated sequences; subsequences (`[a b]`); `.`-separated
  groups as sequence-level shorthand for bracketing each run
  (`a b . c d` = `[a b] [c d]`); polyrhythm/superposition with `,` inside
  `[ ]`; random choice with `|` inside `[ ]`; fast (`*n`, with an optional
  `%` ratio factor such as `*4%2`); slow (`/n`); alternation (`<a b c>`,
  one element per cycle); replicate (`!n`); elongate (standalone `_` and
  postfix `@n`); random removal/degrade (`?` and `?p`); sample index
  (`name:n`); Euclidean rhythms (`(n,k)` and `(n,k,rot)`); and polymeter
  (`{a b, c d e}`, with an optional `%n` step-count override).
- **Not covered, and deliberately so**, because the reference page does not
  document them for Tidal (as opposed to Strudel, a separate JavaScript port
  of the same notation that extends it further): a bare, number-less `!`
  step (Strudel's `c!`/`c!!` shorthand); range notation (`0..3`); chord
  notation inside a mini-notation string (Tidal builds chords with a
  separate Haskell-level `chord`/arpeggiation API, not mini-notation
  syntax); `,` or `|` as separators inside `< >` or `{ }` (only whitespace
  and `,` respectively are documented there); and a random `?` seed syntax.
  None of these appear anywhere in the reference page's examples.
- **Names vs. numbers are not distinguished semantically.** A step's value
  (`atomValue`) accepts either a `NAME` token (e.g. `bd`, `arpy`) or a
  `NUMBER` token (e.g. a numeric pattern step, or a purely-numeric sample
  name like `808`), since the two are lexically ambiguous and Tidal uses
  both in the same syntactic position (`808:4` is a numeric-looking sample
  name with an index, while `0 1 2` is a genuine numeric pattern). This
  grammar does not try to tell them apart.
- **Euclidean rhythms, replicate, and degrade are modeled as postfix
  modifiers** attachable to any step (an atom, a rest, a bracketed group,
  an alternation, or a polymeter), matching how the reference page's
  examples apply them (`bd(3,8)`, `bass:1(7,16)`, `[bd*4]/2`). The reference
  page does not give a full precedence table for stacking multiple
  modifiers on one step, so this grammar allows any number of modifiers in
  sequence without otherwise constraining their order.

Entry rule: `pattern`.

## Examples

The `examples/` directory contains 14 mini-notation snippets: a plain
sequence with a rest; fast/slow with a ratio factor; polyrhythm via `,`
inside `[ ]`; random choice via `|`; alternation, including a nested
alternation; replicate and both elongation forms; random removal with and
without an explicit probability; sample indices, including a purely numeric
sample name; Euclidean rhythms with and without rotation; polymeter with and
without a `%` step-count override; `.`-grouping; a single bare atom; and a
numeric pattern including a negative number and a numeric alternation.
