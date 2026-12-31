# COMIT Grammar

[COMIT](https://en.wikipedia.org/wiki/COMIT) is a pattern-matching and
string-rewriting programming language designed in 1957-58 by Victor H.
Yngve at MIT for mechanical translation and other symbolic
(non-numerical) computation. It is one of the earliest languages built
specifically for natural-language processing, and it directly
influenced later string-processing languages such as SNOBOL (see
`../snobol/` in this repository). A COMIT program is a sequence of named
rules; each rule matches a pattern of "constituents" against a
workspace, optionally binds pieces of the match to numbered variables,
rewrites the workspace, and names the next rule to execute.

## Source

Victor H. Yngve, Research Laboratory of Electronics and Computation
Center, Massachusetts Institute of Technology.

## Specification

- [Yngve, "A Programming Language for Mechanical Translation,"
  Mechanical Translation, vol. 5, no. 1 (July 1958), pp. 25-41](https://aclanthology.org/www.mt-archive.info/50/MT-1958-Yngve.pdf) --
  the original paper introducing COMIT; a complete manual of the
  language as it existed at that point, including the five-section rule
  format, workspace/constituent/subscript model, dollar-sign pattern
  variables, the dispatcher, list/dictionary look-up, and I/O
  abbreviations. Saved locally at
  [`docs/mt-1958-yngve-comit.pdf`](docs/mt-1958-yngve-comit.pdf).
- [Yngve, "The COMIT system for mechanical translation," IFIP/UNESCO
  International Conference on Information Processing (Paris,
  1959)](https://aclanthology.org/www.mt-archive.info/50/IFIP-1959-Yngve.pdf) --
  a shorter follow-up description with several additional worked
  examples (subscript carry-over, the dispatcher used for an n-way
  branch, escaped literal punctuation characters). Saved locally at
  [`docs/ifip-1959-yngve-comit.pdf`](docs/ifip-1959-yngve-comit.pdf).

The later, more complete *COMIT Programmer's Reference Manual* (MIT
Press, 1961/1962) is listed in library and museum catalogs (e.g. the
[Computer History Museum catalog](https://www.computerhistory.org/collections/catalog/102665122))
but no downloadable copy of it could be found; this grammar is built
from the two papers above instead.

## Notes

This grammar models COMIT's rule syntax -- name section, left half,
right half, routing section, and go-to, each separated as the 1958
paper specifies (`=` between left and right half, `//` between right
half and routing, a space before the go-to) -- one rule per source
line. It supports:

- left/right-half constituents separated by `+`, with `/`-introduced
  subscript lists separated by `,`;
- the definite dollar sign (`$1`, `$2`, ...) and indefinite dollar sign
  (`$`) pattern variables;
- a bare number in a left or right half referring back to an
  already-matched constituent (COMIT's form of variable binding/reuse);
- logical subscripts with values and the `*`-plus-reference carry-over
  notation (e.g. `NO*1`, `G-C*2`), and numerical subscripts with the
  `.`, `.G`, and `.L` forms;
- the routing section's dispatcher entries (`STOP NO`, `BRANCH A B D`)
  and `*`-prefixed input/output/list abbreviations (`*RAA2`, `*WAM1`,
  `*L1 2`, ...);
- `*` as a rule name (an automatically-run rule) and as a go-to (fall
  through to the next rule in sequence);
- a leading hyphen plus name in the name section, for the first entry of
  a look-up list.

Scope limitations, documented here rather than silently glossed over:

- **Subrules are not modeled.** A real COMIT rule may carry several
  subrules, each dispatched to at random or by a dispatcher entry, with
  only the *first* subrule's line holding the rule name (subsequent
  subrules start with just a subrule name in whatever column). Which
  token is the subrule name versus the start of the left half is, in
  general, resolved only by knowing what rules/subrules already exist
  elsewhere in the program -- it is not statically parseable from one
  line in isolation. This grammar instead treats every rule's name
  section as exactly one name (or `*`, or a hyphen plus name), so each
  example here uses a distinct rule name per branch instead of subrules
  of one rule.
- **List entries with a blank name section are not modeled**, for the
  same reason: this grammar's `ruleHeader` is mandatory, so every rule
  (including later entries of a look-up list) needs a name, `*`, or
  `-name`. See `examples/example09.comit`.
- **Numerical-subscript increment/decrement markers (`.I`, `.D`) are
  not modeled** beyond the plain `.`, `.G` (greater than), and `.L`
  (less than) forms, to keep the subscript grammar from needing two
  periods in one subscript.
- Card-based conventions with no real analogue in a plain text file --
  column 1 significance, hyphenating a rule across punched cards, the
  72-character card width -- are not modeled; this grammar instead
  requires one rule per source line.
- The `*`-prefixed escape convention for writing literal punctuation
  characters in the workspace (e.g. `*(`, `*+`, `*)`) is modeled as a
  single lexer token per escaped character, following Fig. 12 of the
  1958 paper.

Entry rule: `program`
