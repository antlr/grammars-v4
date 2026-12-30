MODULE RecArrSet;

TYPE
  Point = RECORD
    x, y: INTEGER;
  END;

  Matrix = ARRAY [0 .. 2], [0 .. 2] OF REAL;

  Digits = SET OF [0 .. 9];

VAR
  p: Point;
  m: Matrix;
  d: Digits;

BEGIN
  p := Point{x := 1, y := 2};
  m[0, 0] := 1.0;
  d := Digits{1, 2, 3 .. 5};
  IF 3 IN d THEN
    p.x := p.x + 1;
  END;
END RecArrSet.
