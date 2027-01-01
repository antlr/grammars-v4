-- Region declaration and a parallel array declared over it.
program example2;

config var n: integer = 10;

region R = [1..n, 1..n];

var A: [R] integer;

procedure example2();
[R] begin
  A := 0;
end;
