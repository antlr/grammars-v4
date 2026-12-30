MODULE Procs;

PROCEDURE Add(a, b: INTEGER): INTEGER =
  BEGIN
    RETURN a + b;
  END Add;

PROCEDURE Swap(VAR a, b: INTEGER) =
  VAR
    tmp: INTEGER;
  BEGIN
    tmp := a;
    a := b;
    b := tmp;
  END Swap;

VAR
  x, y, z: INTEGER;

BEGIN
  x := 1;
  y := 2;
  z := Add(x, y);
  Swap(x, y);
END Procs.
