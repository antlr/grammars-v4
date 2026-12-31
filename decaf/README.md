# Decaf Grammar

Decaf is a small, strongly-typed, object-oriented teaching language used
in introductory compilers courses, with a syntax resembling a
stripped-down C/C++/Java. This grammar implements the variant defined for
[Simon Fraser University's CMPT-379 "Compilers" course](https://www.cs.sfu.ca/~anoop/courses/CMPT-379-Fall-2010/)
(Fall 2010), as specified by Anoop Sarkar.

A Decaf program is a single `class` declaration containing field
declarations (including fixed-size one-dimensional arrays of `int` or
`bool`) and method declarations. Methods have explicit return types (or
`void`), and the program must define a parameterless `void main()` method
as its entry point. Statements include `if`/`else`, `while`, `for`,
`break`, `continue`, `return`, assignment, method calls, and `callout`
calls to external library functions (such as `print_int` and
`read_int`). Expressions follow standard C-like precedence and
associativity, including a `rot` bit-rotation operator.

## Source

[CMPT-379 course page, Simon Fraser University](https://www.cs.sfu.ca/~anoop/courses/CMPT-379-Fall-2010/)

## Specification

[Decaf Language Definition, Anoop Sarkar, September 13, 2010](https://www.cs.sfu.ca/~anoop/courses/CMPT-379-Fall-2010/decafspec.pdf)

## Notes

The spec PDF above is saved locally at `docs/decafspec.pdf`; this grammar
was built and checked against that copy.

This SFU variant of Decaf is considerably smaller than Stanford's
better-known Decaf (used in CS143): the keywords `extends`, `new`, and
`null` are explicitly reserved "for future extension" and the spec states
they do not appear anywhere else in the language definition (Section
4.1). As a result, this version of Decaf has no inheritance, no object
instantiation beyond the single top-level class, and no null literal —
a Decaf program is exactly one class declaration with field and method
declarations (Section 5, "Reference Grammar"). Grammars with similar
names exist for other universities' Decaf variants (e.g. Stanford); do
not assume they are syntax-compatible with this one.

Other scope notes, all following directly from the spec:

- Arrays are declared only at the global (class) scope with a
  compile-time constant size, and cannot be method parameters or local
  variables (Section 6.1).
- `bool` and `int` are the only types; characters are represented as
  `int` (a `charConstant` evaluates to its ASCII value) and there is no
  distinct character type (Section 6.2).
- Only single-line `//` comments are defined by the spec (Section 4);
  there is no block-comment syntax in Decaf.
- String and character constants cannot span multiple lines and support
  the escape sequences `\t \v \r \n \a \f \b \\ \' \"` (Sections 4.3–4.4).
  This grammar accepts well-formed constants; it does not attempt to
  reproduce the spec's informative discussion of specific lexical error
  messages (unterminated/invalid constants), since those are diagnostics
  for a hand-written lexer rather than context-free grammar productions.
- Field initializers (`type id = constant;`) only accept a single
  identifier with a scalar constant initializer, not an array declarator
  — this mirrors the reference grammar's two distinct `field-decl`
  alternatives (Section 5).

Entry rule: `program`
