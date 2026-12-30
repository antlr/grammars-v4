# Gambas Grammar

[Gambas](https://gambas.sourceforge.net/) is a free/open-source, Visual
Basic-compatible RAD (Rapid Application Development) language and IDE for
Linux. A Gambas project is organized as a collection of `.class` source
files (plus form and module files that share the same statement syntax),
compiled and run by the Gambas interpreter/IDE rather than Microsoft's
runtime.

## Source

[Gambas official website and wiki](https://gambaswiki.org/wiki/doc/home)

## Specification

[Gambas Language Reference index](https://gambaswiki.org/wiki/lang) —
the full index of language keywords, statements, operators and functions
(`IF`, `FOR`, `DIM`, `SUB`, `FUNCTION`, `CLASS`, `PROPERTY`, etc). This
grammar was written and checked against that reference, in particular:

* [Method Declaration](https://gambaswiki.org/wiki/lang/methoddecl) — the
  authoritative syntax for `SUB`/`FUNCTION`/`PROCEDURE` declarations
  (visibility, `STATIC`, `FAST`/`UNSAFE`, parameters, `OPTIONAL`/`BYREF`).
* [DIM](https://gambaswiki.org/wiki/lang/dim) and
  [Local Variable Declaration](https://gambaswiki.org/wiki/lang/localdecl)
* [IF](https://gambaswiki.org/wiki/lang/if),
  [FOR](https://gambaswiki.org/wiki/lang/for),
  [FOR EACH](https://gambaswiki.org/wiki/lang/foreach),
  [DO](https://gambaswiki.org/wiki/lang/do),
  [WHILE](https://gambaswiki.org/wiki/lang/while),
  [SELECT](https://gambaswiki.org/wiki/lang/select)
* [NEW](https://gambaswiki.org/wiki/lang/new) and
  [CLASS](https://gambaswiki.org/wiki/lang/class)
* [Property Declaration](https://gambaswiki.org/wiki/lang/propdecl)
* [Gambas Object Model](https://gambaswiki.org/wiki/doc/object-model) —
  class/module structure, inheritance, events and special methods.
* [Differences From Visual Basic](https://gambaswiki.org/wiki/doc/diffvb) —
  the Gambas project's own account of how it diverges from VB/VBA/VBScript.

All of the above pages were fetched and verified to resolve (HTTP 200)
while writing this grammar, and copies are saved locally under
[`gambas/docs/`](docs/) per this repository's convention of keeping the
reference material a grammar was built against alongside the grammar
itself (`home.html`, `lang-index.html`, `methoddecl.html`, `dim.html`,
`if.html`, `for.html`, `foreach.html`, `do.html`, `while.html`,
`select.html`, `new.html`, `class.html`, `propdecl.html`,
`object-model.html`, `diffvb.html`).

## Notes

### Scope, compared to `vb6/`, `vba/` and `vbscript/`

Gambas is a distinct, independently-specified language that happens to be
syntactically close to Visual Basic; it is not a VB dialect in the way
VBScript is. This grammar is its own top-level grammar rather than a
variant of `vb6/VisualBasic6Parser.g4` or `vba/vba6/vba.g4`, because of
real, user-visible syntax differences:

* **Case-sensitive identifiers.** Unlike VB6/VBA/VBScript (where `Foo` and
  `foo` name the same symbol), Gambas identifiers are case-sensitive at the
  symbol-table level. This grammar's `IDENTIFIER` lexer rule matches
  letters literally (not through the `caseInsensitive` option, which this
  grammar — like `vbscript.g4` — only applies to *keyword* tokens), so two
  identifiers differing only in case produce distinct token text.
* **`END IF` / `ENDIF` as block terminators**, not a single `END IF`
  convention mirrored everywhere: other blocks close with their own
  dedicated keyword (`NEXT` for `FOR`/`FOR EACH`, `WEND` for `WHILE`,
  `LOOP` for `DO`, `END SELECT` for `SELECT CASE`) and methods close with a
  bare `END` — never `END SUB`/`END FUNCTION`, which VB6/VBA/VBScript all
  require. See [Method Declaration](https://gambaswiki.org/wiki/lang/methoddecl).
* **Mandatory `PUBLIC`/`PRIVATE` visibility on every top-level
  declaration.** A VB6/VBA/VBScript `Sub`/`Function` may be declared with
  no visibility keyword (defaulting to `Public`); Gambas requires one
  explicitly on every `SUB`/`FUNCTION`/`PROCEDURE` and on every class
  field, matching the project's own grammar in `methoddecl`.
* **`.class`-file structure.** A Gambas source file is the body of an
  implicit class: field declarations (`PUBLIC`/`PRIVATE name AS Type`,
  with no `DIM` keyword at class scope), an optional `INHERITS` clause,
  `CONST`/`EVENT` declarations, and `SUB`/`FUNCTION`/`PROPERTY` members,
  conventionally preceded by the comment line `' Gambas class file`. VB6
  instead models `.frm`/`.bas`/`.cls` files with their own distinct
  `VERSION`/`BEGIN`/`Attribute` header blocks that Gambas has no
  equivalent of; this grammar does not attempt to parse that VB6-specific
  header syntax.
* **`NEW` as an assignment-only object-creation construct** with an
  `AS "EventName"` clause that gives the new object a name so it can raise
  events to its creator (`hButton = New Button(Me) AS "MyButton"`), rather
  than VB6/VBA's `Dim x As New Foo` / `Set x = New Foo` idiom or
  VBScript's plain `New ClassName` with no event-naming syntax at all.
  See [NEW](https://gambaswiki.org/wiki/lang/new).
* **Gambas-specific type syntax**, e.g. `DIM x AS Integer`, inline array
  bounds on the type itself (`DIM a AS New Integer[9]`,
  `DIM m AS New Float[3, 3]`), and array literals
  (`DIM names AS String[] = ["fr", "it", "es"]`) — VB6/VBA instead declare
  array bounds directly after the variable name (`Dim a(9) As Integer`).
* **No `Set`/implicit-call ambiguity.** VB6/VBA/VBScript distinguish object
  assignment with the `Set` keyword and support bare "command syntax"
  statement calls with no parentheses; this grammar follows Gambas's own
  convention of writing every sub/function call with explicit
  parentheses, since Gambas does not have VB's `Set` statement.

### Other notes

* Comments are a leading `'` to end of line; there is no `REM` form in
  Gambas (unlike VB6/VBA/VBScript).
* `Else If` (two words) and `ElseIf` (one word) are both accepted, per
  Gambas's documented `IF` syntax.
* `END IF` (two words) and `ENDIF` (one word) are both accepted as the
  block-`IF` terminator.
* `TRY` is modeled as the single-statement form documented on the
  Gambas wiki (`TRY statement`); this grammar does not model a
  block `TRY`/`CATCH`/`FINALLY` form, since the primary reference page
  only documents the one-statement form (a separate `CATCH` page exists
  in the language index but a full try/catch block was not found
  documented in the pages fetched while writing this grammar).
* Keyword tokens are matched case-insensitively (`Dim`, `DIM`, and `dim`
  are all accepted), matching the Gambas IDE's own tolerance of keyword
  casing, while `IDENTIFIER` tokens remain case-sensitive as noted above.

Entry rule: `sourceFile`
