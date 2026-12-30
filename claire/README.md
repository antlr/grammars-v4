# CLAIRE Grammar

[CLAIRE](https://sites.google.com/view/claire4) is a
functional, object-oriented and rule-based programming language designed by
Yves Caseau (with Francois Laburthe), originally for constraint programming,
planning and combinatorial optimization problems. It combines a Lisp-like
functional core with CLOS/Smalltalk-style classes and multi-methods, set/list
comprehensions, and declarative rules.

## Source

[The CLAIRE Programming Language, official site (CLAIRE 4)](https://sites.google.com/view/claire4)

## Specification

- [CLAIRE 4 Grammar reference](https://sites.google.com/view/claire4/reference/claire-grammar) —
  the current online reference's summary grammar for programs, blocks,
  definitions, statements, conditionals, loops, and set/list expressions.
- [CLAIRE 4 "Objects and Classes" reference](https://sites.google.com/view/claire4/reference/objects-and-classes) —
  class, slot, and method definition syntax and examples.
- Caseau & Laburthe, ["The CLAIRE Programming Language"](https://www.di.ens.fr/reports/1998/liens-98-12.A4.pdf),
  LIENS technical report 98-12 (A4 edition), 1998 — see Appendix A, "CLAIRE
  Description", for the full lexical conventions and formal (BNF-style)
  grammar that this file's parser rules are modeled after, including the
  binary-operator precedence table used for `op` in this grammar.

Local copies of all three documents (fetched and verified to resolve while
writing this grammar) are kept in `docs/` in this directory:
`docs/claire-grammar-reference.txt`, `docs/claire-objects-and-classes.txt`,
and `docs/claire-programming-language-liens-98-12.pdf`. The two `.txt` files
are plain-text extractions of the two Google Sites reference pages — the
pages themselves are served as a large Google Sites JS/CSS application
shell with the actual article text assembled client-side, so a raw saved
copy of the live page is mostly framework chrome (OAuth/analytics/CDN
boilerplate) rather than readable content, and it also contains malformed
URLs (e.g. a trailing stray backslash) that break this repository's
stale-link checker tooling; the `.txt` files keep just the real article
text.

## Notes

This grammar targets CLAIRE 4's core expression/statement syntax as
summarized by the two reference pages above and by Appendix A of the 1998
technical report (the formal grammar in the report, and the online
reference's grammar, agree on the shape of these constructs across CLAIRE
versions 3 and 4). It covers:

- Class definitions with `<:`, including parametric classes
  (`stack[of] <: thing(of:type, content:list[any])`) and slot/property
  lists with optional default values (`age:integer = 0`).
- Function and method definitions using both arrow forms,
  `name(params) : range -> body` and `name(params) : range => body`.
  CLAIRE does not have a separate method-definition syntax: a "method" is
  simply a function whose first parameter's declared type selects which
  class it dispatches on (e.g. `area(s:square) : float -> s.side * s.side`).
- Named-value definitions (`pi :: 3.14159`).
- `if`/`else` used as an expression or a statement, `for`/`while`/`until`
  loops, `let`/`when` bindings, `case`/`try`/`catch`/`branch`.
- List and set literals (`list(...)`, `set(...)`, `{...}`), comprehensions
  (`list { x in xs | p(x) }`), and the `forall`/`some`/`exists` quantifiers.
- Arithmetic, relational, and the common set/boolean binary operators
  (`+ - * / mod`, `= != < > <= >=`, `& |`, `..`, `U \`, `add delete meet
  join cons but min max`, etc.), as listed in the report's operator
  precedence table.
- `//` line comments (also passed through to generated code, per the
  report), `;` line comments (kept for backward compatibility with older
  CLAIRE), and `/* ... */` block comments.

Scope limitations and simplifications, since CLAIRE's own formal grammar is
ambiguous without the reader's full operator-precedence table and symbol/
namespace machinery built in:

- All binary operators recognized by the `op` rule are parsed at a single,
  uniform left-associative precedence level, rather than the seven-level
  precedence table in Appendix A (`as` tightest, then `^`, then the
  `add`/`meet`/arithmetic-`*` group, then `+`/`-`, then `..`, then `U`/`\`,
  then the comparisons, then `:=`, then `&`/`|` loosest). Parenthesize
  mixed-precedence expressions in example/test input accordingly.
- CLAIRE's declarative `rule(...)` definitions, qualified
  (`namespace/name`) identifiers, module/`provide`/`require` declarations,
  and the external-function (`function!(...)`) syntax are not implemented.
- Unary minus is not implemented as a prefix operator; write `0 - x`
  instead of `-x` (this matches how the report's own grammar summary
  treats `-` as strictly a binary operator in `<operation>`, with negative
  numeric literals handled separately at the lexical level, which this
  grammar also does not implement — write literals as non-negative and
  subtract instead).
- Symbol/namespace status (`private`/`export`), `function!` external
  declarations, and second-order ("type with var") typing forms from
  Appendix A are not implemented; `type` positions accept plain and
  parametric class references (`list[integer]`, `stack[of]`) only.

Entry rule: `program`
