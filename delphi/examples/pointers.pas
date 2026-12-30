program Pointers;

type
  PInteger = ^Integer;

var
  X: Integer;
  P: PInteger;
  List: array[1..3] of PInteger;
  Idx: Integer;

begin
  X := 42;
  P := @X;
  P^ := 100;
  WriteLn(P^);

  for Idx := 1 to 3 do
    List[Idx] := @X;
end.
