-- [R]-scoped statements, including nested region-scoped writeln calls,
-- modeled on the UW ZPL "test_grid" reference example.
program example3;

config var n: integer = 4;

region R = [1..n, 1..n];
       Grid = [::, ::];

var A: [R] integer;
    Tot: [Grid] integer;
    total: integer;

procedure example3();
[R] begin
  A := (Index1 - 1) * n + Index2;
  writeln(A);

  [Grid] Tot := 0;
  writeln(Tot);
  [Grid] writeln(Tot);

  Tot += A;
  writeln(Tot);

  [Grid] total := +<< Tot;
  writeln(total);
end;
