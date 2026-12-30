% A module with multiple interface/implementation sections and
% several interacting predicates and functions, using a
% parameterised ("generic") discriminated union type.
:- module queue.
:- interface.

:- type queue(T) ---> queue(list(T), list(T)).

:- func init = queue(T).
:- pred is_empty(queue(T)::in) is semidet.
:- pred enqueue(T::in, queue(T)::in, queue(T)::out) is det.
:- pred dequeue(queue(T)::in, T::out, queue(T)::out) is semidet.

:- implementation.

init = queue([], []).

is_empty(queue([], [])).

enqueue(Item, queue(Front, Back), queue(Front, [Item | Back])).

dequeue(queue(Front, Back), Item, Rest) :-
    ( if Front = [H | T] then
        Item = H,
        Rest = queue(T, Back)
    else
        Back \= [],
        reverse(Back, [Item | NewFront]),
        Rest = queue(NewFront, [])
    ).
