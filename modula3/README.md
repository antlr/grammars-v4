# Modula-3 Grammar

[Modula-3](https://en.wikipedia.org/wiki/Modula-3) is a programming language
designed in 1988-1989 at DEC's Systems Research Center (SRC) and Olivetti
Research Center as a successor to Modula-2, intended to bring exception
handling, garbage-collected objects, threads, and generic modules to a
Modula-2-style systems programming language while remaining small and
suitable for formal definition.

## Source

* [elego Software Solutions / CM3 (Critical Mass Modula-3)](https://modula3.elegosoft.com/cm3/) -
  the maintained open-source Modula-3 distribution and its documentation.
* [Software Preservation Group archive of the DEC SRC Modula-3 releases](https://softwarepreservation.computerhistory.org/modula3/)

## Specification

* [Modula-3 Language Definition, SRC Research Report 52 (revised, Nov 1989)](https://softwarepreservation.computerhistory.org/modula3/doc/SRC-RR-52.pdf) -
  the authoritative language report by Cardelli, Donahue, Glassman, Jordan,
  Kalsow and Nelson, including the full concrete syntax this grammar is
  modeled on.
* [Modula-3: Language definition (CM3 reference manual, HTML)](https://modula3.elegosoft.com/cm3/doc/reference/complete/html/Modula_3_Language_definitio.html) -
  a more easily browsable HTML rendering of the same language definition,
  maintained as part of the CM3 reference manual.

## Notes

The `modula3.elegosoft.com` domain (both the Source and the HTML reference
manual link above) could not be reached from the environment this grammar
was written in — every request timed out at the TCP level — so this grammar
was checked against the SRC-RR-52.pdf language report above instead, which
is the primary source the elegosoft HTML page itself renders. A future
contributor with working access to `elegosoft.com` is encouraged to confirm
the HTML link still resolves for them.

This grammar targets the syntax described in the 1989 language report, not
any later CM3-specific extensions. Compared to `modula2pim4/` (the Modula-2
PIM4 grammar also in this repository), this grammar covers a distinct,
larger language surface:

* `INTERFACE` / `MODULE` compilation units, including `IMPLEMENTATION`-less
  module bodies, `GENERIC INTERFACE` / `GENERIC MODULE` declarations, and
  generic instantiation (`MODULE X = G(A, B) END X.`), none of which exist
  in Modula-2.
* `OBJECT` types with `METHODS` and `OVERRIDES`, including single
  inheritance via a named supertype and `BRANDED` object/record types.
* Opaque types (`TYPE T <: Public;`) and their `REVEAL`-ed concrete form.
* Exception handling: `EXCEPTION` declarations (with an optional carried
  value type), `RAISE`, and `TRY ... EXCEPT ... END` / `TRY ... FINALLY ...
  END`.
* `TYPECASE` (runtime type dispatch) and `LOCK` (mutex-guarded statement
  blocks), both specific to Modula-3's object/thread model.
* `SET`, subrange, enumeration, packed (`BITS n FOR T`), and traced/untraced
  reference (`REF`, `UNTRACED REF`) types, record/array/set constructors,
  and the `&` text-concatenation operator.

Known simplifications/limitations, to keep the grammar LL and the examples
tractable:

* Nested nested-comment support (Modula-3 comments nest arbitrarily; this
  grammar treats `(* ... *)` as a single non-nesting block comment) and
  pragmas (`<* ... *>`) are both recognized but their contents are skipped
  rather than parsed.
* A handful of built-in procedures (e.g. `NEW`) take a *type* as their first
  actual argument in the real language; this grammar accepts any expression
  there, so a call like `NEW(T, field := v)` parses, but `NEW(REF ARRAY OF
  INTEGER, n)` with an anonymous, non-named type literal in argument
  position does not (name the type first, as in the included examples).
* Only one level of interface qualification (`Interface.Name`) is
  supported in `qualident`, matching ordinary Modula-3 usage.

Entry rule: `compilationUnit`
