# AspectJ Grammar

[AspectJ](https://eclipse.dev/aspectj/) is a seamless aspect-oriented
extension to the Java programming language, developed originally at
Xerox PARC and now maintained by the Eclipse Foundation. It adds
**aspects** — modular units of cross-cutting behavior — expressed either in
its own extended Java syntax (`aspect`, `pointcut`, `before`/`after`/`around`
advice, `declare parents`/`declare warning`/`declare error`) or, from
AspectJ 5 onward, as plain annotations on ordinary Java source
(`@Aspect`, `@Before`, `@Pointcut`, ...).

## Source

The [Eclipse Foundation](https://eclipse.dev/aspectj/) is the current owner
and publisher of AspectJ.

## Specification

- [AspectJ Quick Reference (Programming Guide, Appendix A)](https://www.eclipse.org/aspectj/doc/released/progguide/quick.html) —
  the authoritative syntax summary for aspect declarations, pointcut
  designators, advice, and `declare` forms that this grammar's parser rules
  are modeled after. Saved locally at `docs/quick-reference.html`.
- [Pointcuts (Programming Guide)](https://www.eclipse.org/aspectj/doc/released/progguide/semantics-pointcuts.html) —
  the full semantics and syntax of each pointcut designator
  (`call`, `execution`, `within`, `args`, `this`, `target`, `cflow`, ...).
  Saved locally at `docs/semantics-pointcuts.html`.
- [Chapter 9, "An Annotation Based Development Style" (AspectJ 5 Developer's Notebook)](https://www.eclipse.org/aspectj/doc/released/adk15notebook/ataspectj.html) —
  the `@AspectJ` annotation-style syntax (`@Aspect`, `@Before`, `@Pointcut`,
  ...) that this grammar's lexer-mode handling of `@`-prefixed annotations
  targets. Saved locally at `docs/ataspectj.html`.
- [Pointcuts and Advice (AspectJ 5 Developer's Notebook)](https://www.eclipse.org/aspectj/doc/released/adk15notebook/ataspectj-pcadvice.html) —
  the annotation forms of pointcuts and advice. Saved locally at
  `docs/ataspectj-pcadvice.html`.
- [Declare statements (AspectJ 5 Developer's Notebook)](https://www.eclipse.org/aspectj/doc/released/adk15notebook/ataspectj-declare.html) —
  the annotation forms of `declare parents`/`declare warning`/`declare
  error`/`declare precedence`. Saved locally at `docs/ataspectj-declare.html`.

The grammar's original 2015 header comment linked `eclipse.org/aspectj/doc/next/...`
pages; those URLs now redirect to the Eclipse Foundation's generic 404 page,
so this README and the `.g4` header comments point at the current
`doc/released/...` locations on the same site instead.

## Notes

This grammar builds on top of this repository's own ANTLR4 Java grammar
(`java/java/JavaLexer.g4`, `java/java/JavaParser.g4`), imported via ANTLR4's
grammar `import` mechanism (`import JavaLexer;` / `import JavaParser;`),
rather than duplicating all of Java's own lexical and syntactic rules.
`AspectJLexer.g4` adds lexer modes to recognize the `@`-prefixed annotation
form of AspectJ (switching into and back out of ordinary Java token
recognition), and `AspectJParser.g4` overrides and extends specific
productions (`typeDeclaration`, `annotation`, `statement`, ...) to add
aspect/pointcut/advice/declare syntax on top of the inherited Java grammar.
`compilationunit`, the entry rule, is inherited unmodified from
`JavaParser` and already ends in `EOF`.

This was a pre-existing, previously-disabled grammar (originally contributed
in 2015) that had fallen out of sync with this repository's own Java
grammar, which has since renamed several of the lexer tokens and parser
rules AspectJ's grammar depended on (e.g. `Identifier` → `IDENTIFIER`,
`StringLiteral` → `STRING_LITERAL`, the single `IntegerLiteral` rule split
into `DECIMAL_LITERAL`/`HEX_LITERAL`/`OCT_LITERAL`/`BINARY_LITERAL`, `type` →
`typeType`, `constructorBody` and `statementExpression` label names
replacing what used to be separate rules, and a `JavaParserBase` superclass
providing `this.IsNotIdentifierAssign()`/`this.DoLastRecordComponent()`
semantic predicates that the imported Java grammar's rules now require).
Fixing it required updating these references throughout `AspectJLexer.g4`/
`AspectJParser.g4` to match the current Java grammar, and adding
`Java/AspectJParserBase.java` (this grammar's own copy, since ANTLR's
grammar `import` does not propagate the `superClass` option from the
imported grammar — only the importing grammar's own `options` block is
honored). It's named `AspectJParserBase`, not `JavaParserBase`, so its
filename doesn't collide with `java/java`'s own `Java/JavaParserBase.java`
when Trash copies both directories' per-target support files for a build.

Only the **Java** target is currently supported, since the custom
`AspectJParserBase` predicate logic is plain Java (following this repository's
`this.<name>` convention for the predicate calls themselves, so a future
per-target `transformGrammar.py` and base-class file could extend this to
other targets, but none has been written yet).

Scope limitations:

- The combined (extended-syntax) and annotation (`@AspectJ`) styles are
  both parseable in the same file, since real AspectJ source is typically
  one style or the other, not both in the same compilation unit, but the
  grammar does not enforce that separation.
- `pointcutExpression` is parsed as whatever appears inside the double
  quotes of an annotation-style pointcut string (the `String` value syntax
  of `@Before("execution(...)")`); the grammar does not re-parse the quoted
  pointcut expression's own internal grammar from inside the annotation
  lexer modes (that part is matched more permissively than the combined
  syntax's own `pointcutExpression` rule).

Entry rule: `compilationunit`
