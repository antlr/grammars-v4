-- if / elsif / else, modeled on the ZPL reference manual's control
-- structure examples.
program example6;

config var maxage: integer = 65;

var age: integer;
    result: integer;

procedure mycomp(x: double; y: double): integer;
begin
  if (x < y) then
    return -1;
  elsif (x = y) then
    return 0;
  else
    return 1;
  end;
end;

procedure example6();
begin
  if (age > maxage) then
    writeln("Age too large!");
  else
    writeln("Age ok");
  end;
  result := mycomp(1.0, 2.0);
end;
