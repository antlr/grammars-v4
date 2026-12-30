# ALGOL 68 Grammar

[ALGOL 68](https://en.wikipedia.org/wiki/ALGOL_68) is the 1968 successor to
ALGOL 60, standardized by IFIP Working Group 2.1 as the "Revised Report on
the Algorithmic Language ALGOL 68." It introduced a much richer type system
than ALGOL 60 (user-defined "modes" including structures, united/union
modes, and flexible/bound arrays), orthogonal design (procedures, including
the main program itself, are ordinary first-class values), and collateral
(concurrent-looking) as well as serial clauses.

## Source

[IFIP Working Group 2.1](https://en.wikipedia.org/wiki/IFIP_Working_Group_2.1),
the group responsible for ALGOL 60, ALGOL 68, and their successors.

## Specification

* [Revised Report on the Algorithmic Language ALGOL 68](https://softwarepreservation.computerhistory.org/ALGOL/report/Algol68_revised_report-AB.pdf)
  (van Wijngaarden, Mailloux, Peck, Koster, et al., 1976) -- the authoritative
  reference this grammar is derived from, hosted by the Computer History
  Museum's Software Preservation Group.
* [Software Preservation Group: ALGOL project page](https://softwarepreservation.computerhistory.org/ALGOL/)
  -- index of further ALGOL 60/68 reports, implementation notes, and history.
* [Wikipedia: ALGOL 68](https://en.wikipedia.org/wiki/ALGOL_68) -- overview,
  history, and a side-by-side comparison with ALGOL 60 and other languages.

## Notes

### Scope, compared to `algol60/`

ALGOL 68 is a distinct, substantially larger language than ALGOL 60, not a
later dialect of it -- hence its own top-level `algol68/` grammar directory
rather than an extension of `algol60/`. Where `algol60/` grammar covers a
language with a small, fixed set of declarator keywords (`real`, `integer`,
`boolean`, `array`, `switch`, `procedure`) and no user-extensible type
system, this grammar additionally covers ALGOL 68's:

* user-defined "modes" (`mode point = struct (int x, int y);`),
* united/union modes (`mode intorstring = union (int, string);`),
* flexible and bound-pair array modes (`[1:n] real a;`, `flex [1:0] int xs;`),
* procedures as ordinary first-class values (`proc (int) int sq = (int n) int: n * n;`),
* collateral clauses (comma-separated parallel-looking clauses, used both
  for building structured values and for argument lists, as distinct from
  `;`-separated serial clauses), and
* `case ... in ... out ... esac`, which ALGOL 60 has no equivalent of.

### Stropping regime

ALGOL 68 source text can be written in several different "stropping
regimes" that are different textual spellings of the exact same abstract
program: bold words (`begin`, `end`, `proc`, `mode`, ...), point stropping
(`.begin`, `.end`, ...), upper-case stropping (`BEGIN`, `END`, ...), and
quote stropping (`'begin'`, `'end'`, ...). This grammar implements only the
bold-word regime -- the most common and most readable of the four, and the
one almost every surviving example program and compiler uses by default --
and does not attempt to recognize the other three.

### Other deliberate limitations

This is a pragmatic subset grammar covering the language's core shape
(serial and collateral clauses; mode, variable, and procedure declarations;
`if/elif/else/fi`; `case/in/out/esac`; `for/from/by/to/while/do/od` loops;
the usual arithmetic/relational/boolean operators and precedence), enough
to parse real-looking programs exercising each of those constructs. It
deliberately does not implement:

* operator-defining declarations (`OP`/`PRIO`), i.e. user-defined operator
  symbols and their priorities -- only the built-in operators are supported;
* the standard transput (I/O) library's grammar (`print`, `read`, `newline`,
  etc. are parsed as ordinary procedure calls/identifiers, which is
  sufficient to parse programs that use them, but their special formatting
  argument syntax is not separately modeled);
* multiple-field grouping in a single `struct`/formal-parameter declarator
  (e.g. `struct (int x, y)` sharing one mode across two names) -- write
  each field with its own mode instead (`struct (int x, int y)`);
* the short bold-word comment pair `co ... co` -- only the unambiguous long
  spelling `comment ... comment` is implemented, to avoid the lexical
  ambiguity between a bare `co` comment-opener and any identifier that
  merely starts with `co` (e.g. `count`); the symbol comment pair `# ... #`
  is implemented as given.

Entry rule: `program`
