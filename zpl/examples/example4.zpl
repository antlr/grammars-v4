-- Direction declarations and the @ (and wrap-@) operator.
program example4;

config var n: integer = 8;
           m: integer = 8;

direction north = [-1, 0];
          south = [1, 0];
          east = [0, 1];
          west = [0, -1];

region R = [1..n, 1..m];
       BigR = [0..n+1, 0..m+1];

var A: [R] double;
    B: [BigR] double;
    C: [BigR] double;

procedure example4();
begin
  [R] A := B@west + C@east;
  [BigR] A := B@^east;
end;
