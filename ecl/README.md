# ECL Grammar

[ECL](https://en.wikipedia.org/wiki/ECL_(data-centric_programming_language))
("Enterprise Control Language") is a declarative, data-centric programming
language created by LexisNexis Risk Solutions for its HPCC Systems ("High
Performance Computing Cluster") big-data platform. It is used to express
data transformations, queries, and workflows that run across a distributed
cluster; definitions are non-procedural (order-independent), and most of the
language's work is done through a large library of built-in functions
(`DATASET`, `TABLE`, `SORT`, `JOIN`, `TRANSFORM`, `PROJECT`, `DEDUP`, ...)
rather than imperative statements.

## Source

https://github.com/hpcc-systems/HPCC-Platform

## Specification

[ECL Language Reference](https://cdn.hpccsystems.com/releases/CE-Candidate-10.6.12/docs/EN_US/ECLLanguageReference_EN_US-10.6.12-1.pdf),
HPCC Systems, Boca Raton Documentation Team, version 10.6.12-1. Also
available as HTML at https://hpccsystems.com/training/documentation/html.

## Notes

ECL is a very large language whose semantics lean heavily on a correspondingly
large library of built-in functions (see "Built-in Functions and Actions" in
the Language Reference, which alone runs several hundred pages). This grammar
focuses on the syntactic core documented in "ECL Basics", "Expressions and
Operators", "Value Types", "Record Structures and Files", and "Special
Structures", and models every built-in function/action (`OUTPUT`, `DATASET`,
`TABLE`, `IF`, `MAP`, `CASE`, `JOIN`, `TRANSFORM` the function used as a
TRANSFORM-structure's caller, etc.) generically as an ordinary function call
- it does not special-case each built-in's own argument shape. Specific
simplifications and omissions:

- **Keywords are reserved unconditionally.** The real language reserves
  words only within the context where they're meaningful (the manual's own
  example: `ds2 := DEDUP(ds, ds.all, ALL);` uses `all` as both a field name
  and the `ALL` option in the same call). This grammar hard-reserves the
  small set of words it needs structurally (`RECORD`, `END`, `MODULE`,
  `FUNCTION`, `TRANSFORM`, `MACRO`, `IMPORT`, `EXPORT`, `SHARED`, `LOCAL`,
  `SELF`, `AND`/`OR`/`NOT`/`IN`/`BETWEEN`/`DIV`, `SET`/`OF`, `TRUE`/`FALSE`,
  `NAMED`, `UNSIGNED`, `CONST`, `FROM`/`AS`) and otherwise treats every other
  identifier - including most keywords that appear only inside a specific
  built-in's own documented option list (`ALL`, `LEFT`, `RIGHT`, `KEYED`,
  `STORED`, `GROUP`, `DISTRIBUTED`, `SKIP`, ...) - as a plain, unconstrained
  identifier.
- **Built-in value types are not individually modeled.** Numeric
  width/scale suffixes (`STRING20`, `INTEGER4`, `UNSIGNED8`, `DECIMAL9_2`,
  `UDECIMAL10`, `REAL4`) lex as a single identifier and are accepted
  generically as a type name (`typeSpec`'s `baseTypeName`), rather than the
  grammar validating the specific base keyword (`STRING`, `INTEGER`, ...)
  against its allowed numeric-suffix/parameter shape from the "Value Types"
  chapter.
- **`IFBLOCK`, `TYPE` (alien data types), `INTERFACE`, `EMBED`/`BEGINC++`,
  `PARSE` pattern values, and `XPATH` field annotations are not modeled.**
  These are all documented in their own sections of the Language Reference
  but are comparatively advanced/rare constructs; none of this grammar's
  examples use them.
- **Preprocessor directives (`#OPTION`, `#TEXT`, `#UNIQUENAME`,
  `#WORKUNIT`, ...) are not modeled** - they belong to a separate,
  textually-substituted preprocessing pass over the source before real ECL
  parsing begins, per the Language Reference's own "ECL Preprocessor
  directives" appendix.
- **The scope resolution operator (`^`)** is modeled exactly as shown in the
  manual's own worked example (`^.x`, `^^.x`, `^^^.x` - each extra `^` skips
  one more level and is always immediately followed by `.`), not as a
  general prefix on any reference.
- **String literal prefixes** (`x'...'`, `D'...'`, `U'...'`, `U8'...'`,
  `V'...'`, `Q'...'`, and their triple-quoted `'''...'''` multiline forms)
  are modeled as documented in the "Constants" section, with escape
  sequences handled generically rather than validated per-type.
- **Type casts** (`(STRING)x`, `(INTEGER)(expr)`) are modeled as a
  parenthesized type name immediately followed by an operand, matching every
  cast example in the reference; this is a deliberately narrow rule (a type
  name has no other legal use directly inside parentheses in this grammar)
  rather than a fully general C-style cast grammar.
- **Record-set, set, and string operators** (`+`, `&`, `-` used on
  datasets/sets/strings rather than numbers) share the same lexical tokens
  and precedence level as the arithmetic operators of the same spelling,
  since ECL itself overloads these operators by operand type rather than
  giving them distinct syntax.
- **`MACRO`'s token-substitution body** is approximated as an ordinary
  sequence of statements (optionally ending in a semicolon-less trailing
  expression, for a "Value macro" like the manual's `CrossTab` example) -
  real `MACRO` bodies are lexically substituted token streams that need not
  even be syntactically valid ECL on their own, which no context-free
  grammar can faithfully represent.

Entry rule: `program`
