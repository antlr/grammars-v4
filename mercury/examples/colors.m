% A discriminated union type with zero-arity constructors, plus a
% predicate implemented as a disjunction of unification equations
% (Mercury's usual encoding of a "switch" over a discriminated union).
:- module colors.
:- interface.

:- type color
    --->    red
    ;       green
    ;       blue.

:- pred complement(color::in, color::out) is det.

:- implementation.

complement(Color, Complement) :-
    ( Color = red, Complement = green
    ; Color = green, Complement = red
    ; Color = blue, Complement = blue
    ).
