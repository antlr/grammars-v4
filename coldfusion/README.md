# ColdFusion / CFML Grammar

[ColdFusion](https://en.wikipedia.org/wiki/ColdFusion) is a web application
scripting platform first released by Allaire in 1995. Its native markup
language, CFML (ColdFusion Markup Language), is distinctive for being
tag-based like HTML — `<cfset x = 5>`, `<cfif>...<cfelseif>...<cfelse>...</cfif>`,
`<cfloop>`, `<cfoutput>` — rather than a conventional curly-brace scripting
syntax. A later addition, `<cfscript>` / CFC "script syntax", layers a more
JavaScript/Java-like dialect on top for the same underlying engine. CFML is
still implemented today by both Adobe ColdFusion and the open-source
[Lucee](https://www.lucee.org/) engine.

## Source

[Adobe ColdFusion](https://helpx.adobe.com/coldfusion/) and
[Lucee](https://www.lucee.org/) are the two actively maintained CFML engines.

## Specification

CFML has no single formal language specification; the authoritative
references are the engines' own tag/function documentation:

* [cfdocs.org](https://cfdocs.org/) — a community-maintained, engine-neutral
  CFML tag and function reference (see e.g.
  [cfdocs.org/cfif](https://cfdocs.org/cfif),
  [cfdocs.org/cfset](https://cfdocs.org/cfset),
  [cfdocs.org/cfloop](https://cfdocs.org/cfloop),
  [cfdocs.org/cfoutput](https://cfdocs.org/cfoutput),
  [cfdocs.org/cffunction](https://cfdocs.org/cffunction),
  [cfdocs.org/cfargument](https://cfdocs.org/cfargument),
  [cfdocs.org/cfquery](https://cfdocs.org/cfquery))
* [Lucee tag reference](https://docs.lucee.org/reference/tags.html) — the
  Lucee engine's own tags documentation, listing the same core tag set
* Adobe's own `helpx.adobe.com/coldfusion` CFML reference pages return
  HTTP 403/404 to automated fetches at the time of writing, so this README
  links to the two reference sources above instead, which were both
  verified to resolve and to document the tags this grammar covers.

## Scope

This grammar covers **tag syntax CFML** (`.cfm`/`.cfc` files using angle-bracket
tags), which is the historically distinctive, original (1995-era) concrete
syntax of ColdFusion. It is the primary focus of this grammar, per the scope
chosen for this contribution. Specifically modeled:

* `<cfset ...>` and `<cfreturn ...>`, whose "attribute" is a single CFML
  expression read up to the closing `>`
* `<cfif ...> ... <cfelseif ...> ... <cfelse> ... </cfif>`
* `<cfloop ...> ... </cfloop>` (list, index/`from`/`to`/`step`, and query
  forms — these all use ordinary `name="value"` attributes, so one grammar
  rule covers all three)
* `<cfoutput ...> ... </cfoutput>` (including query-driven output)
* `<cffunction ...> ... </cffunction>` and `<cfargument ...>`
* `<cfquery ...> ... </cfquery>`
* `#expression#` output/interpolation syntax, and the `##` escape for a
  literal `#`
* CFML's own `<!--- ... --->` comments, plus plain HTML `<!-- ... -->`
  comments and a `<!DOCTYPE ...>`/`<!...>` declaration, since CFML pages are
  normally interleaved with ordinary HTML markup
* Any other tag (other CF tags such as `<cfcomponent>`, or plain HTML tags
  like `<html>`, `<div>`, `<table>`) is accepted generically as markup with
  `name="value"` attributes and balanced open/close tags, without being
  semantically modeled tag-by-tag

A minimal CFML expression grammar is included to parse the content of
`cfset`/`cfif`/`cfelseif`/`cfreturn` and `#...#` output (identifiers,
numbers, strings, member/index access, function calls, arithmetic, string
concatenation with `&`, and the classic word-based comparison/logical
operators `GT`/`LT`/`GTE`/`LTE`/`EQ`/`NEQ`/`AND`/`OR`/`NOT`/`MOD` as well as
their symbolic equivalents). This is enough to parse realistic examples, but
is not a complete model of CFML expression semantics or precedence.

### Deliberate scope limitations

* **Script syntax** (`<cfscript>` blocks, and `.cfc` files written entirely
  in script syntax) is *not* parsed in depth. A `<cfscript>` block is
  recognized and consumed as a single opaque token, the same way this
  repo's `html/` grammar treats `<script>` bodies. One example
  (`examples/13_cfscript_block.cfm`) demonstrates this.
* Tag and attribute names are expected in **lowercase** (`cfset`, not
  `CFSET` or `CfSet`). Real CFML tag/attribute names are case-insensitive;
  this grammar does not implement that case-folding, matching the
  lowercase convention used throughout the example corpus.
* Quoted attribute values and quoted strings inside expressions are lexed
  as opaque string literals; a `#...#` expression written *inside* such a
  quoted string (e.g. `"Hello #name#"`) is not further decomposed by this
  grammar.
* Symbolic relational/logical operators (`>`, `<`, `==`, `&&`, …) are only
  unambiguous inside `#...#` output expressions if they don't collide with
  the tag-closing `>` — tag-syntax CFML conventionally uses the word
  operators (`GT`, `LT`, `EQ`, …) for exactly this reason inside
  `cfif`/`cfset`/`cfreturn`, and the examples follow that convention.
* A handful of tags with prefix overlap with the modeled set (e.g.
  `<cfsetting>` vs. `<cfset>`) are not disambiguated and are not exercised
  by the examples; only the specific tag names listed under Scope above are
  given dedicated lexer tokens.

Entry rule: `cfmlDocument`
