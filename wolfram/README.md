# Wolfram Language (Mathematica) Grammar

The [Wolfram Language](https://en.wikipedia.org/wiki/Wolfram_Language) is the
programming language developed by Wolfram Research and used by
[Mathematica](https://www.wolfram.com/mathematica/) (the product) and the
Wolfram Engine/Notebook ecosystem. "Mathematica" is the name of the software
product; "Wolfram Language" is the name of the underlying language, which is
why this grammar directory is named `wolfram`. The language is built around a
single uniform notion of symbolic expression, pattern matching and
term-rewriting rules, with notation for lists, associations, pure functions
and a very large infix/prefix/postfix operator set layered on top.

## Source

[Wolfram Research](https://www.wolfram.com/language/) -- the Wolfram Language
product overview.

## Specification

The authoritative reference is the Wolfram Language & System Documentation
Center:

* [Wolfram Language Syntax](https://reference.wolfram.com/language/guide/Syntax.html) --
  overview/index of syntax topics (brackets, operators, patterns, pure
  functions, ...).
* [Input Syntax](https://reference.wolfram.com/language/tutorial/InputSyntax.html) --
  how code is typed and interpreted: characters, numbers, strings, brackets,
  symbol names.
* [Operator Input Forms](https://reference.wolfram.com/language/tutorial/OperatorInputForms.html) --
  the full operator table, including precedence and grouping, that this
  grammar's `expr` rule approximates.
* [Patterns](https://reference.wolfram.com/language/tutorial/Patterns.html) --
  blanks (`_`, `__`, `___`), named patterns, and pattern-matching semantics.
* [Wolfram Language reference home](https://reference.wolfram.com/language/) --
  full documentation center, including every built-in symbol.

## Notes

### Subset covered

This grammar covers the Wolfram Language's general-purpose *expression*
syntax -- the part of the language a `.wl`/`.m` script or a notebook input
cell is built from -- not any particular built-in function's semantics:

* Numbers: integers, reals (`3.14`, `.5`, `2.`), scientific notation
  (`1.5*^10`), arbitrary base notation (`16^^FF`, `2^^1010.01`), and
  precision marks (`3.14159\`10`).
* Strings (`"..."`, with backslash escapes) and nested comments
  (`(* ... (* nested *) ... *)`).
* Symbols, including context-qualified names (`` Global`x ``, `` System`Plus ``).
* Pattern/blank notation: `_`, `__`, `___`, `x_`, `x__Symbol`, `_Integer`,
  and `Optional` defaults (`x_:10`).
* Lists (`{1, 2, 3}`) and associations (`<|"a" -> 1|>`).
* `Part` indexing (`expr[[i]]`) and ordinary function application
  (`f[x, y]`), including chained application (`f[x][y]`).
* Pure (anonymous) functions: `#`, `#1`, `##`, `##2` slots with the
  trailing `&` (`Function`) operator.
* `Out` references: `%`, `%%`, `%3`.
* Rules and replacement: `->`, `:>`, `/.`, `//.`, and pattern `Condition`
  (`/;`).
* Assignment forms: `=`, `:=`, `^=`, `^:=`, `+=`, `-=`, `*=`, `/=`, and
  `Unset` (`x=.`).
* The arithmetic/logical/relational/structural operator families: `+ - * /
  ^ ! !! ++ --`, `== != === =!= < > <= >=`, `&& || !`, `;;` (`Span`),
  `@ /@ @@ @@@ //` (prefix/map/apply/postfix application), `<>`
  (`StringJoin`), `.` (`Dot`), `|` (`Alternatives`), `?` (`PatternTest`),
  `.. ...` (`Repeated`/`RepeatedNull`), and `;` (`CompoundExpression`).

Because the Wolfram Language has **no reserved words** -- `If`, `While`,
`For`, `Module`, `Block`, `With`, `Function`, `Integer`, `Print`, and every
other built-in are ordinary symbols -- control-flow and scoping constructs
like `If[cond, then, else]`, `Module[{x, y}, body]`, `While[cond, body]`, and
`For[init, cond, incr, body]` require **no special grammar rules at all**:
they parse through the same generic function-application alternative as any
other `f[...]` call. `examples/07-control-flow.wl` and
`examples/08-module-block.wl` demonstrate this.

### Deliberately out of scope

* **Built-in function/symbol names are not enumerated.** There are
  thousands of them (`Plus`, `Map`, `Module`, `Integer`, `NumberQ`, ...),
  and they are not distinguished from user-defined symbols in any way --
  both are lexed identically as `SYMBOL`. A real implementation would
  resolve these semantically, not syntactically.
* **Two-dimensional notebook input** (`Sqrt`, fractions, superscripts
  typeset directly as box structures, palette-entered special characters)
  is not covered; only the one-dimensional linear-syntax form (what you
  type on a keyboard, or what `InputForm`/`FullForm` produce) is.
  Special/named Unicode characters used in identifiers or operators
  (`\[Alpha]`, `\[Rule]`, etc.) are likewise not covered.
* **String-embedded expressions** (`` <* expr *> `` inside strings) are not
  supported; strings are parsed as plain escaped text.
* **Implicit multiplication by juxtaposition** (`2 x` meaning `Times[2, x]`,
  or `2 x y`) is not supported -- it is a well-known source of ambiguity for
  LL parsers (it would conflict with this grammar's handling of sequential
  top-level expressions, among other things), so an explicit `*` is
  required between factors in this grammar.
* **`TagSet`/`TagSetDelayed`** (`sym /: lhs = rhs`) and a number of rarer
  assignment/pattern forms are not implemented.
* The precedence/associativity table in `WolframParser.g4`'s `expr` rule is
  a close approximation of the real
  [operator table](https://reference.wolfram.com/language/tutorial/OperatorInputForms.html),
  not a verbatim transcription of it -- the real table has dozens more
  entries than are reproduced here. Corner cases involving operators not
  covered above may associate differently than the real Wolfram kernel.
* `Part` syntax (`expr[[i]]`) is recognized in the *parser* as two adjacent
  `[` / `]` tokens rather than as dedicated `[[`/`]]` lexer tokens, because
  lexing `]]` greedily would misparse the end of ordinary nested calls like
  `If[cond, f[x]]` (two separate closing `]`s) as a single `Part`-close
  token. See the comment above `LBRACKET` in `WolframLexer.g4`.

Entry rule: `program`
