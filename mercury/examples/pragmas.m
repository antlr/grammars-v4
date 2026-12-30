% A :- pragma directive, and an abstract (interface-only) type whose
% representation is hidden from the interface section.
:- module pragmas.
:- interface.

:- type counter.

:- func zero = counter.
:- func increment(counter) = counter.
:- func value(counter) = int.

:- pragma inline(increment/1).

:- implementation.

:- type counter ---> counter(int).

zero = counter(0).
increment(counter(N)) = counter(N + 1).
value(counter(N)) = N.
