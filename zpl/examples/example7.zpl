-- while and for loops, including "to"/"downto"/"by" and a blank array
-- reference.
program example7;

var tabsize: integer;
    table: [1..10] integer;
    i: integer;
    origin: integer;

procedure leftshift(var x: integer);
begin
  x -= 10;
end;

procedure example7();
begin
  for i := 1 to tabsize do
    table[i] := 0;
  end;

  table[] := 0;

  for i := 10 downto 1 by 2 do
    table[i] := i;
  end;

  while (origin > 0) do
    leftshift(origin);
  end;
end;
