% A func declaration and a recursive func clause, exercising
% arithmetic operators and an if-then-else expression.
:- module factorial.
:- interface.

:- func factorial(int) = int.
:- mode factorial(in) = out is det.

:- implementation.

factorial(N) = F :-
    ( if N =< 0 then
        F = 1
    else
        F = N * factorial(N - 1)
    ).
