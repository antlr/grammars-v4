# SCAD (OpenSCAD) Grammar

[OpenSCAD](https://en.wikipedia.org/wiki/OpenSCAD) is a free, script-based
solid-modeling CAD application for describing parametric 3D (and 2D) models
as `.scad` source files. Models are built programmatically from primitives
(`cube`, `sphere`, `cylinder`, ...) combined with transformations
(`translate`, `rotate`, `scale`, ...) and boolean operations (`union`,
`difference`, `intersection`), rather than drawn interactively.

## Source

https://openscad.org/ (the official OpenSCAD project site)

## Specification

https://openscad.org/documentation.html is the official OpenSCAD User Manual
and is also mirrored on the Wikibooks site at
https://en.wikibooks.org/wiki/OpenSCAD_User_Manual, which documents the
language in more detail (statements, expressions, special variables, list
comprehensions, and the built-in modules/functions).

## Notes

This grammar covers the OpenSCAD *language* syntax: include/use directives,
variable assignment, `module`/`function` declarations, `if`/`for`/`let`
statements, module instantiation with the `#`/`%`/`!`/`*` modifier
characters, expressions (arithmetic, relational, logical, ternary, and the
`^` power operator), vectors, ranges (`[start:end]` / `[start:step:end]`),
and list comprehensions (`for`/`if`/`let`/`each`). It does not attempt to
special-case any particular built-in module or function name (`cube`,
`translate`, `echo`, `str`, ...) -- those are parsed generically as module
instantiations or function calls, the same way OpenSCAD's own parser treats
user-defined and built-in names identically at the grammar level.

The `include <path>` / `use <path>` file paths are lexed with a dedicated
lexer mode entered right after the `include`/`use` keyword, so that the
enclosing `<`/`>` do not collide with the `<`/`>` relational operators used
elsewhere in expressions.

Entry rule: `scadFile`
