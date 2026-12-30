MatchQ[5, _Integer]
MatchQ[{1, 2, 3}, {_, _, _}]
first[{x_, ___}] := x
allButFirst[{_, rest___}] := {rest}
optionalArg[x_, y_:10] := x + y
