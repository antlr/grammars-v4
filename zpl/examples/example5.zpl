-- The flood operator (>>) and the reduction operator (<<), including a
-- full reduction into a scalar.
program example5;

config var n: integer = 4;
           m: integer = 4;

region R = [1..n, 1..m];
       TopRow = [1, 1..m];

var A: [R] integer;
    B: [R] integer;
    biggest: integer;

procedure example5();
begin
  [R] A := >>[TopRow] B;
  [TopRow] A := +<<[R] B;
  [R] biggest := max<< B;
end;
