# Oz Grammar

[Oz](https://en.wikipedia.org/wiki/Oz_(programming_language)) is a
multi-paradigm programming language developed at the Universite catholique
de Louvain, first designed by Gert Smolka and his students starting in 1991.
It combines functional, logic, imperative, object-oriented, constraint,
distributed, and concurrent programming in a single language, built around
a small core of control constructs (`local`, `if`, `case`, `proc`, `fun`,
`thread`) and single-assignment/unification variables. Its main
implementation is the [Mozart Programming System](http://mozart2.org/).

## Source

[Mozart Programming System](http://mozart2.org/) (and its documentation hub
at [mozart2.org/documentation/](http://mozart2.org/documentation/))

## Specification

[Tutorial of Oz](http://mozart2.org/mozart-v1/doc-1.4.0/tutorial/index.html),
part of the Mozart 1.4.0 documentation set, is the primary reference used
for this grammar. The broader conceptual reference for the language is
["Concepts, Techniques, and Models of Computer Programming"](http://www.info.ucl.ac.be/~pvr/book.html)
by Peter Van Roy and Seif Haridi, the textbook written around Oz and the
Mozart system.

## Notes

This grammar covers a practical subset of Oz's statement- and
expression-level surface syntax: `local ... in ... end` blocks; variable
binding/unification (`=`); `declare` (with or without a closing `end`,
matching Oz's top-level usage where `declare` can extend to the rest of
the file); `proc {Name Arg1 Arg2} ... end` and `fun {Name Arg1 Arg2} ...
end` definitions, where a `fun` body's value is simply the value of its
final statement/expression (as in real Oz, no special `return` syntax is
required, though a `return` statement is accepted for clarity); procedure
application (`{Name Arg1 Arg2}`); `if ... then ... elseif ... then ...
else ... end`; `case ... of Pattern then ... [] Pattern then ... else ...
end` pattern matching over atoms, numbers, strings, variables, records,
and cons-pairs (`H|T`); `for Var in Lo..Hi do ... end` numeric loops;
`thread ... end`; records with named features (`name(field1:val1
field2:val2)`); list literals (`[1 2 3]`) and cons-pair syntax (`H|T`);
and both comment forms (`% ...` to end of line and `/* ... */` block
comments).

Deliberately out of scope: Oz's full constraint/logic programming surface
(e.g. `choice`/`dis`, explicit search via `{Search.base ...}`), object
system (`class`/`meth`), exception handling (`try`/`catch`/`raise`),
functors/modules, and distributed-programming constructs. These are
documented in the Mozart tutorial's later chapters but are not exercised
by this grammar or its examples.

Entry rule: `program`
