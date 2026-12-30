-- halt, exit, continue, read/write/writeln I/O statements and logical
-- operators, loosely modeled on the SUMMA sample program's error path.
program example10;

config var Afilename: string = "a.dat";
           verbose: boolean = false;

var m, n, p: integer;
    total: double;
    done: boolean;

procedure getInnerDim(): integer;
begin
  if (m <> n) then
    halt("ERROR: Inner dimensions don't match");
  end;
  return m;
end;

procedure example10();
begin
  if (verbose & (m > 0)) then
    write("m = ");
    writeln(m);
  end;

  for p := 1 to n do
    if (p = 3) then
      continue;
    end;
    if (p = n) then
      exit;
    end;
    total += p;
  end;

  done := true | false;
  read(m, n);
end;
