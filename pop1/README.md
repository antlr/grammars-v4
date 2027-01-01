# POP-1 Grammar

POP-1 (1966) is the original POP language designed by Robin Popplestone and
Rod Burstall at the Edinburgh Experimental Programming Unit. It is a
reverse-Polish (stack-based), list-processing language in the LISP family,
intended as an interactive "Package for Online Programming". POP-1 grew
directly out of Popplestone's earlier language COWSEL (COntrolled Working
SpacE Language), which he had built from 1964-66 first on a Ferranti
Pegasus at Leeds and then on a Stantec Zebra borrowed from the Bradford
Institute of Technology, as a reverse-Polish alternative to interpreted
LISP. When Popplestone brought COWSEL to Edinburgh and ran it on the EPU's
Elliott 4120, Donald Michie judged "Cowsel" a poor name and some of its
reserved words (notably `up` in place of the earlier `end` as the function
terminator) were revised; the resulting language was renamed POP, and this
renamed, Edinburgh-era form is what the primary source below documents as
POP-1 (first named as such in internal report EPU-R-17, 1966). Later that
same year Popplestone and Burstall redesigned the language from the ground
up -- adding arrays, floating point, a general-purpose heap-based garbage
collector, and the record/updater mechanism -- producing POP-2, which this
repository already has its own grammar for in `../pop2/`. POP-2 was in turn
the direct ancestor of POP-11, the still-current implementation covered by
`../pop11/`. POP-1 is therefore the distinct, earliest member of the
family: neither `pop2/` nor `pop11/` covers its specific, simpler,
underscored-reserved-word RPN syntax, which is why this grammar has its own
top-level directory.

## Source

Robin Popplestone, ["The Early Development of
POP"](https://web.archive.org/web/20080906044133/http://hopl.murdoch.edu.au/showlanguage2.prx?exp=196)
(1999), hosted by the Encyclopedia of Computer Languages (HOPL) via the
Wayback Machine. This essay is the primary source for this grammar: it
gives two code samples of the same `member` function -- the original
COWSEL form, using single-letter keywords such as `*F`/`*L`/`*D`/`*Q`
(a hangover from the Ferranti Pegasus's very limited fast store), and a
clearer "Zebra Cowsel" form in which those single-letter keywords have been
replaced by underlined reserved words. The essay describes this
underlined-reserved-word form as, in all but name, POP-1 as it existed once
Popplestone brought the language to Edinburgh. A local copy of the fetched
page is saved at `docs/popplestone-early-development-of-pop.html` (and a
plain-text extraction at `docs/popplestone-early-development-of-pop.txt`),
since archive.org snapshots of third-party sites can disappear or change.

Corroborating background: [COWSEL on
Wikipedia](https://en.wikipedia.org/wiki/COWSEL), [POP-2 on
Wikipedia](https://en.wikipedia.org/wiki/POP-2), [POP-11 on
Wikipedia](https://en.wikipedia.org/wiki/POP-11).

## Specification

No formal POP-1 language specification/reference manual is known to survive
publicly online -- unlike POP-2, whose Burstall & Popplestone reference
manual is online (see `../pop2/README.md`), POP-1 predates that kind of
formal documentation and is only described informally, through the essay
above and its worked example. This grammar is therefore built directly from
that essay's own "Zebra Cowsel" sample code and its built-in-function list,
rather than from a separate specification document.

## Notes

This grammar models the "Zebra Cowsel"/POP-1 Edinburgh-era syntax quoted
directly in the essay:

```
function member lambda x y
comment Is x a member of list y;
define
     y atom then *0 end
     y hd x equal then *1 end
     y tl -> y repeat
up
```

- Function definition: `function <name> lambda <param>* define <body> up`.
  Parameters are a plain space-separated list with no enclosing
  parentheses (`lambda x y`, not `lambda(x, y)`); `up` -- the word Donald
  Michie substituted in for the original `end` -- closes the body.
- `comment <text>;`: the word `comment` and everything up to and including
  the next semicolon is discarded, exactly as quoted in the essay and as
  modeled identically in this repo's `../pop2/` grammar.
- Conditional: `<expr> then <body> end`. If the reverse-Polish expression's
  result is true, the body between `then` and `end` runs.
- Iteration: a bare `repeat` statement jumps back to the start of the
  enclosing function body -- the essay describes this as cheaper than
  recursion and shows it used for exactly this purpose in `member`
  (`y tl -> y repeat`).
- Assignment: `<expr> -> <variable>`, the same left-to-right "value flows
  into its destination" arrow later carried over into POP-2 and POP-11.
- Reverse-Polish expressions: an expression is simply a sequence of one or
  more items (identifiers, integer literals, or the quoted-literal form
  below). The essay is explicit that "function applications and variable
  pushes were not distinguished by syntactic form ... but by the properties
  of the identifier" -- so this grammar does not and cannot distinguish a
  function call from a variable push syntactically; both are just an
  `IDENTIFIER` token used as an RPN item, including the built-in functions
  the essay lists: `hd`, `tl`, `cons`, `tohd` (the updater of `hd`, i.e.
  SETCAR), `totl` (the updater of `tl`, i.e. SETCDR), `equal` (recursive
  equality), `+`, `-`, `sp` (print n spaces), `nl` (print n newlines), and
  the more obscure library primitives `rep`, `sela`, `selb`, which the
  essay names but does not further describe.
- Quoted literals: `*0`, `*1`, etc. -- a contraction, in the Zebra Cowsel
  example, of COWSEL's original quote keyword `*Q` followed by a numeral
  (`*Q0`), used in `member` to push a literal 0/1 result.
- List-literal macro syntax: the essay separately describes a later
  extension, Rod Burstall's `REVPOL` item-macro, which let users write
  conventional bracketed, comma-separated, infixed expressions such as
  `<< (1+2), a*b, f(g(1,2)), << a,(b+c)>>,"ab">>` -- quoted directly from
  the essay as the direct ancestor of POP-11's `[% ... %]` list-expression
  syntax. This grammar models that bracketed surface syntax (`<<` ... `>>`,
  with ordinary infix `+`/`-`/`*`/`/`, parenthesised grouping, and
  `name(args)` function-call syntax inside it) as a `listLiteral`, usable
  anywhere an ordinary RPN item is.
- Deliberately not modeled: COWSEL's single-letter-keyword Pegasus-era
  surface syntax (`*F`, `*L2`, `*W`, `*D`, `*Qn`) is a strictly earlier,
  pre-Edinburgh notation that the essay itself presents only as a
  historical curiosity superseded by the underlined-reserved-word form;
  MultiPOP (the later Edinburgh timesharing system built on POP-2, not
  POP-1) and anything specific to POP-2's record/array/float extensions are
  out of scope here -- see `../pop2/README.md` for those.

Entry rule: `program`.

## Examples

The `examples/` directory contains 12 POP-1 programs: the essay's own
`member` function (function definition, the member-list-search idiom,
conditionals, and `repeat`/`up` iteration), a minimal `sp`/`nl` program, a
standalone conditional outside any function, a standalone iteration
example, separate exercises of each built-in list function (`hd`/`tl`/
`cons`, the `tohd`/`totl` updaters, `equal`), the more obscure `sp`/`nl`/
`rep` and `sela`/`selb` library primitives, `+`/`-` arithmetic, the
`<< ... >>` list-literal macro syntax quoted from the essay, and a final,
more involved example combining a function definition, the member idiom,
conditionals, `cons`, assignment, comments, and a list-literal result in
one program.
