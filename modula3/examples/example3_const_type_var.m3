MODULE Consts;

CONST
  Max = 100;
  Pi: REAL = 3.14159;
  Name = "default";

TYPE
  Index = [0 .. Max];
  Color = {Red, Green, Blue};
  IntArray = ARRAY [0 .. 9] OF INTEGER;
  Flags = SET OF Color;

VAR
  i: Index;
  c: Color := Green;
  arr: IntArray;
  f: Flags;

BEGIN
  i := 0;
  c := Red;
  arr[0] := 1;
  f := Flags{Red, Blue};
END Consts.
