# Delphi / Object Pascal Grammar

[Delphi](https://en.wikipedia.org/wiki/Delphi_(software)) is Borland's (now
Embarcadero's) Object Pascal dialect and IDE, first released in 1995. It
extends the 1986 Turbo Pascal "Object Pascal" extensions (`object`-based
types) with a full class-based object model (`class`, visibility sections,
`interface` types, properties), structured exception handling
(`try`/`except`/`finally`/`raise`), the `with` statement, and a
unit system (`unit` / `uses` / `interface` / `implementation` /
`initialization` / `finalization`) for separate compilation. It remains in
active use and development today under Embarcadero/Idera.

## Source

[Delphi (software) — Wikipedia](https://en.wikipedia.org/wiki/Delphi_(software))
gives an overview of the language's history and its current vendor,
Embarcadero Technologies.

## Specification

[*Object Pascal Handbook*, by Marco Cantù](https://lp.embarcadero.com/Object_Pascal_Handbook-First_Part) —
a free, officially Embarcadero-distributed reference e-book covering Object
Pascal syntax, statements, types, procedures/functions, classes,
inheritance, and exception handling. This link was fetched and confirmed
live while writing this grammar.

Embarcadero's fuller online reference is the RAD Studio DocWiki's
[*Delphi Language Guide Index*](https://docwiki.embarcadero.com/RADStudio/en/Delphi_Language_Guide_Index)
(and its companion [*Delphi Language Reference*](https://docwiki.embarcadero.com/RADStudio/Rio/en/Delphi_Reference)).
Both pages are real and current — confirmed to exist, by title and content
summary, via web search — but `docwiki.embarcadero.com` and
`www.embarcadero.com` both return HTTP 403 to every automated fetch tried
while writing this grammar (`curl`, this session's `WebFetch`, and the
Internet Archive's replay of the same pages all failed the same way, most
likely Cloudflare's bot/JS challenge rather than the page being gone — other
`embarcadero.com` subdomains such as `blogs.embarcadero.com` and
`community.embarcadero.com` did resolve normally). A person visiting in an
ordinary browser should have no trouble; this grammar's constructs were
checked against the DocWiki content surfaced in search results and against
the Cantù handbook above, not by directly rendering the DocWiki pages.

## Notes

Scope relative to this repository's separate `pascal` grammar: `pascal`
targets the ISO 7185 standard Pascal language (programs, nested procedures,
`record`/`set`/`array`/`file` types, no object model). This `delphi` grammar
is a distinct, independent top-level grammar — not an extension of `pascal`
— covering the later, much larger Object Pascal/Delphi dialect: units
(`unit`/`uses`/`interface`/`implementation`/`initialization`/`finalization`),
`program`/`library`/`package` source files, `class` and `interface` types
with `strict private`/`private`/`protected`/`public`/`published` visibility
sections, fields, methods (`constructor`/`destructor`/`procedure`/
`function`), method directives (`virtual`/`override`/`overload`/`abstract`/
`reintroduce`/`static`/`inline`/calling conventions), `property` declarations
(`read`/`write`/`index`/`stored`/`default`/`implements`), `class of`
references, `try`/`except`/`on ... do`/`finally`/`raise`, the `with`
statement, and a minimal form of Delphi generics (`TFoo<T>` type and method
declarations).

Known scope limitations:

- Compiler directives (`{$IFDEF}`, `{$R+}`, etc.) are lexed as ordinary
  brace comments and skipped, rather than being parsed as directives —
  consistent with how most grammars in this repository treat such
  directives, but it means conditional-compilation blocks are not
  structurally understood.
- Several Delphi keywords are not reserved words in real Delphi and are
  used as ordinary identifiers in practice (e.g. `Message`, `Read`, `Write`,
  `Index`, `Default`, `Stored`, `Virtual`, `Static`); this grammar treats
  them as keywords but also accepts them back as `identifier` alternatives
  so that declarations such as a property named `Default` or a field
  named `Message` still parse.
- Anonymous methods/closures, attributes (`[Foo]`), `record helper`/
  `class helper`, and the full set of generic constraints are not
  implemented.
- The grammar does not attempt to resolve semantic rules (type checking,
  overload resolution); it only parses.

Entry rule: `goal`
