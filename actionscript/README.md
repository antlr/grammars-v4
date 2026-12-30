# ActionScript Grammar

[ActionScript](https://en.wikipedia.org/wiki/ActionScript) is an
ECMAScript-derived, class-based, optionally-typed object-oriented scripting
language created by Macromedia (later Adobe) for the Flash Player and AIR
runtimes. ActionScript 3.0 -- the version this grammar targets -- is the final
and most fully specified version of the language: it added a real static type
system (`var x:int`, `function foo():void`), packages, and Java-like
class/interface declarations (`class`, `extends`, `implements`, `interface`,
`public`/`private`/`protected`/`internal`) on top of its ES3-derived
expression and statement syntax.

## Source

* [Macromedia/Adobe -- Wikipedia overview and history](https://en.wikipedia.org/wiki/ActionScript)
* [Adobe ActionScript 3.0 Developer's Guide, product page](https://help.adobe.com/en_US/as3/dev/index.html)

## Specification

* [ActionScript 3.0 Language and Components Reference](https://help.adobe.com/en_US/AS3LCR/Flash_10.0/) --
  Adobe's authoritative API/language reference (this link 301-redirects to
  `help.adobe.com/en_US/FlashPlatform/reference/actionscript/3/`, Adobe's
  current hosting location for the same reference).
* [Programming ActionScript 3.0 (Developer's Guide)](https://help.adobe.com/en_US/as3/dev/index.html) --
  Adobe's narrative language guide, covering syntax, types, packages, classes,
  and the statement/expression forms modeled by this grammar.

Both links were verified to resolve (HTTP 200, or a 301 redirect landing on a
200) at the time this grammar was written. The reference site's package/class
tree panels are driven by client-side XHR calls to a now-retired search
backend and no longer populate, but the reference text, guide pages, and
navigation shell that this grammar was checked against are still served.

## How this differs from `javascript/`

This repository's `javascript/` directory already covers ECMAScript,
"plain" JavaScript, JSX, and TypeScript, which are close relatives of
ActionScript 3.0 (all are C-family, ECMAScript-lineage languages with similar
expression/statement syntax). `actionscript/` is a separate top-level
directory rather than another module under `javascript/` because AS3's type
system and declaration syntax are not a stylistic variant of any of those --
they are closer to Java's:

* AS3 variable, parameter, and function-return types use a trailing
  `:type` annotation (`var x:int`, `function foo():void`), not TypeScript's
  structural/union type-annotation syntax or JS's absence of types.
* AS3 has first-class `package { ... }` blocks as the top-level compilation
  unit, which none of the `javascript/` grammars model.
* AS3 access modifiers (`public`/`private`/`protected`/`internal`) and
  `class`/`interface`/`extends`/`implements` declarations are closer to
  Java/C# than to any JavaScript class syntax (there is no AS3 analog of
  ESM's `import {x} from 'y'`/`export`, nor of TypeScript's structural
  interfaces, generics, or union types).
* AS3-only operators and statement forms -- `is`, `as`, `for each (... in ...)`,
  E4X (XML literals, out of scope for this grammar) -- have no equivalent in
  the `javascript/` grammars.

Reusing the `javascript/` grammars directly would require either bolting AS3's
type system onto an ECMAScript grammar not designed for it, or stripping out
ECMAScript-only features (template literals, destructuring, `let`/`const`
block scoping semantics, modules) that AS3 never had. A dedicated grammar
keeps both languages simpler to maintain.

## Notes

* **E4X (ECMAScript for XML)** -- AS3 supports inline XML literals and E4X
  query/filter expressions (`<foo/>`, `x.@attr`, `x..descendant`). This
  grammar does not implement E4X; it is a relatively rarely used, legacy
  Flash-era feature and would substantially complicate lexing (XML literals
  are not regular and interact with the rest of the lexer/parser much like
  JSX does). Contributions adding it are welcome.
* **Namespaces** -- AS3's custom namespace feature (`namespace ns = "..."`,
  `use namespace ns`, and namespace-qualified member access) is not modeled.
  Only the four built-in access-modifier keywords
  (`public`/`private`/`protected`/`internal`) are supported.
* **Conditional compilation** (`CONFIG::DEBUG`) and compiler directives
  (`#include`, server-side `include`) are not modeled.
* Metadata annotations (`[Bindable]`, `[Event(name="...", type="...")]`) are
  modeled only in their common bracketed-call-like form, attached to package
  directives and class members.
* Vector syntax (`Vector.<T>`) is modeled as a generic-looking suffix on
  `typeName` so that `new Vector.<String>()` and `var v:Vector.<int>` parse;
  AS3's actual generics support is limited to the single built-in `Vector`
  type, so this is not a general generics facility.

Entry rule: `compilationUnit`
