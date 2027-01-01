# Taxi Grammar

[Taxi](https://esolangs.org/wiki/Taxi) is an esoteric programming language
created by Sean "BigZaphod" Heber in which a program drives a taxicab around
a fixed map of named destinations. Passengers represent numbers and strings:
they are declared as waiting at a location, picked up, and automatically
dropped off (with an effect such as printing, arithmetic, or string
manipulation) when the cab arrives at their destination. Reaching the Taxi
Garage starts and ends the program, and a labeled "Switch to plan" jump is
the language's only control-flow construct.

## Source

https://esolangs.org/wiki/Taxi

## Specification

The esolangs.org wiki page above is a short overview; the canonical, detailed
specification (the full destination table, sentence forms, and example
programs) is the language author's own page:
https://bigzaphod.github.io/Taxi/

## Notes

This grammar models the structural/lexical syntax described on those two
pages: `Go to <Location>: <direction> <turns>.` sentences, `<value> is
waiting at <Location>.` passenger declarations (restricted on the real map
to Starchild Numerology and Writer's Depot, but accepted here at any
location), `Pickup a/another passenger going to <Location>.` pickups,
bracketed `[...]` text used interchangeably as labels and comments, and
`Switch to plan "<label>" [if no one is waiting].` jumps, the closest thing
Taxi has to a loop/conditional. It does not implement the runtime semantics
of any destination (arithmetic, string case conversion, stack/queue
ordering, I/O, fuel consumption, the three-passenger seating limit, etc.) —
those are documented on the specification page but are not something a
syntax grammar enforces. There is no explicit "drop off" statement in real
Taxi; drop-off and payment happen automatically upon arrival, so this
grammar has no rule for it either. Earlier drafts of this task description
guessed at additional vocabulary ("Switch to lane", "Go straight/left/right",
`[<N> passengers]`) that turned out not to exist in the real language once
both pages were fetched and checked; this grammar follows the verified
syntax instead.

Entry rule: `program`
