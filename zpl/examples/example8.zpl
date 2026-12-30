-- repeat/until, a record type, and basic arithmetic including unary
-- minus and exponentiation.
program example8;

type coord = record
               x: double;
               y: double;
             end;

var length: integer;
    done: boolean;
    origin: coord;
    area: double;

procedure example8();
begin
  repeat
    length /= 2;
    done := (length < 100);
  until (done);

  area := -origin.x * origin.y + (2.0 ^ 3.0) - 1;
end;
