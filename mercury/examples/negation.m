% Negation and existential/universal quantification in a goal.
:- module negation.
:- interface.

:- pred all_nonzero(list(int)::in) is semidet.
:- pred none_negative(list(int)::in) is semidet.

:- implementation.

all_nonzero(List) :-
    not (some [X] (member(X, List), X = 0)).

none_negative(List) :-
    not (some [X] (member(X, List), X < 0)).
