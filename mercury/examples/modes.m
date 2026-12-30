% Separate :- pred and :- mode declarations (rather than inlining the
% mode in the pred declaration), plus an :- inst declaration.
:- module modes.
:- interface.

:- inst nonempty_list == bound([ground | ground]).

:- pred first(list(T), T).
:- mode first(in, out) is semidet.
:- mode first(in(nonempty_list), out) is det.

:- implementation.

first([Head | _], Head).
