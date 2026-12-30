% Recursive predicate over a list, using cons-cell list syntax and
% an if-then-else to pick the base case.
:- module list_sum.
:- interface.

:- pred sum_list(list(int)::in, int::out) is det.

:- implementation.

sum_list(List, Sum) :-
    ( if List = [] then
        Sum = 0
    else
        List = [Head | Tail],
        sum_list(Tail, TailSum),
        Sum = Head + TailSum
    ).
