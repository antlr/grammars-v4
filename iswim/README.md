# ISWIM Grammar

[ISWIM](https://en.wikipedia.org/wiki/ISWIM) ("If you See What I Mean") is a
programming-language *design* proposed by Peter J. Landin in 1966. It is not
a single implemented language but "a family of languages" meant to separate
a language's "problem-oriented" primitives from a common, general-purpose
core: an expression-oriented, mostly-functional system with user-coined
names, `where`/`let` clauses, infixed operators and conditional expressions.
ISWIM's `where`-clauses and, above all, its layout-based "offside rule" for
delimiting program structure directly influenced later languages, most
visibly Haskell's (and ML's) layout rule.

## Source

Peter J. Landin, Univac Division of Sperry Rand Corp. (the paper's author
and affiliation; ISWIM itself was never released as a product by any
organization).

## Specification

Peter J. Landin, ["The Next 700 Programming
Languages,"](https://www.cs.cmu.edu/~crary/819-f09/Landin66.pdf)
*Communications of the ACM*, Vol. 9, No. 3, March 1966, pp. 157-166 (a
freely-accessible scanned copy hosted by Carnegie Mellon University; the
canonical publisher record is
[doi:10.1145/365230.365257](https://doi.org/10.1145/365230.365257), but
ACM's own `dl.acm.org`/`doi.org` pages returned HTTP 403 to automated
fetches while preparing this grammar -- the CMU copy above is linked
instead because it resolves, and a local copy is also saved, see Notes). A
copy is saved locally at
[`docs/landin-1966-next-700-languages.pdf`](docs/landin-1966-next-700-languages.pdf).

## Notes

**ISWIM was a paper design, never implemented by Landin in this form.**
The paper itself says plainly that it describes "a family of unimplemented
computing languages." It gives "reference ISWIM"'s concrete syntax almost
entirely by informal worked examples rather than a complete BNF grammar
(Landin's own Section 5 gives a structure definition for an abstract tree
language, "abstract ISWIM," and says concrete/"logical ISWIM" syntax is
illustrated only "by a few examples whose meaning should be obvious").
There is therefore no single ground-truth concrete grammar to transcribe;
this `.g4` is a best-effort, consistent reconstruction built directly from
the paper's own examples, with every reasonably-inferred addition called
out below. Treat this grammar as "a faithful implementation of the
constructs Landin showed," not as "the ISWIM compiler Landin would have
built."

**Verified directly from the paper's text/examples:**

- The `where`-notation and its abbreviation `let x = M; L` for
  `L where x = M` (Section 2).
- The offside rule itself (Section 3): "The southeast quadrant that just
  contains the phrase's first symbol must contain the entire phrase, except
  possibly for bracketed subsegments." Implemented the same way this
  repository's other layout-sensitive grammars implement Python's
  structurally identical rule (see `gdscript/Java/GDScriptLexerBase.java`,
  which `Java/IswimLexerBase.java` here is adapted from): a lexer base class
  tracks an indentation-column stack and synthesizes `INDENT`/`DEDENT`/
  `NEWLINE` tokens, letting a `where`-clause's simultaneous definitions be
  written one per line under a column instead of joined with explicit
  `and`/`;` punctuation -- parentheses are exempted from the rule exactly
  as the paper says ("except possibly for bracketed subsegments").
- The `amessage` grammar sketch in Section 5: a demand (`Print a+2b`) or a
  definition (`Def x=a+2b where rec`).
- The `aexp` categories from the same section: simple (identifier),
  combination/application (`sin(a+2b)`, infixed `a+2b`), conditional,
  two-armed (`p -> a+2b; 2a-b`) and one-armed (`q -> 2a-b`), listing
  (`a+b, c+d, e+f`), and "beet" (where-expression, `x(x+1) where x=a+2b`).
- The `adef` forms from the same section: standard (`x=a+2b`), functionform
  (`f(x) = x(x+1)`), circular/`rec` (`rec f(n) = (n=0) -> 1; n*f(n-1)`),
  simultaneous/`and` (`x=a+2b and y=2a-b`), and the tuple-destructuring
  Group-1 rule `(D'')` example `(x, (y, z), w) = M`.
- Program-point definitions (`ppf(x) = x(x+1)`): the paper is explicit that
  these have **no distinguishing concrete syntax** from an ordinary
  functionform definition -- what makes one a program-point is purely the
  stated semantics (applying it terminates the enclosing where-expression
  early). The grammar therefore does not, and per the paper cannot,
  distinguish them structurally; see `examples/15_program_point_definition.iswim`.

**Reasonably inferred / extended, not given explicit syntax by the paper:**

- `Print` and `Def` as the top-level message keywords: these come from the
  worked example row in the Section 5 table, but the paper never states a
  grammar rule for the top-level "message" form beyond that one row, so
  the exact keyword set/placement is taken on faith from that single
  example.
- Numeric-literal and identifier lexical syntax, and that implicit
  juxtaposition multiplication (the paper's own hand-written math notation
  `2a-b`, `ax^2+bx+c`) is **not** valid concrete ISWIM syntax here --
  reference ISWIM's actual token grammar for numbers/names is never given,
  so this grammar requires an explicit `*` (`2*a-b`) the way a real
  combination-based concrete syntax would need it. Exponentiation (`x^2`)
  is likewise not implemented, since the paper gives it only in
  hand-written mathematical notation, never as ISWIM concrete syntax.
  Comparison operators (`<`, `>`, `<=`, `>=`, `=`, `<>`) are included by
  straightforward analogy with the arithmetic infix operators the paper
  does show, since ISWIM's conditional expressions need some kind of
  boolean-valued condition and the paper does not spell out a comparison
  operator table.
- `--` line comments: the paper has no fixed physical representation for
  comments (or indeed for most punctuation -- it explicitly separates
  "logical" from "physical" ISWIM and discusses only the logical level).
  `--` is borrowed from ISWIM's own later descendants (ML, Haskell) as a
  reasonable physical convention for this grammar's examples.
- Assignment, "program-points" as actual jump-like control transfers, and
  the imperative/non-functional subset of ISWIM are explicitly described
  in the paper (Section 1, "program-point...precipitates premature
  termination...") as specified "in terms of the underlying abstract
  machine" in a companion paper ("see [2]") that is **not** this paper and
  was not consulted -- so no imperative/assignment syntax is implemented
  here at all, only the purely-functional subsystem the 1966 CACM paper
  itself actually specifies.
- The `iterate`/`while` combinators and the broader imperative-vs-
  declarative discussion appear only in the paper's published Q&A
  discussion transcript (a panel discussion following the talk, with
  Floyd, Strachey, Irons, Landin, et al.), not in Landin's own formal
  specification of ISWIM -- they are deliberately **not** implemented here
  since they are not part of ISWIM's design proper.
- Exact operator precedence (`*`/`/` over `+`/`-` over comparisons over
  `->` conditionals) follows ordinary mathematical convention, since the
  paper's own precedence-relation mechanism (Section 7, footnote on
  prefixed/infixed/postfixed operators and "a precedence relation defined
  over the union of these subsets") is left as a parameter of a specific
  "logical ISWIM," not fixed by the paper for "reference ISWIM" itself.

Entry rule: `program`
