-- Procedure prototypes, constants, enumerated types, and extern
-- declarations for interfacing with C code.
program example9;

constant pi = 3.14159;
         maxiters = 100;

type color = (red, green, blue);

prototype mycomp(x: double; y: double): integer;

extern constant M_PI: double;
extern var errno: integer;
extern type timezone = opaque;
extern prototype gettimeofday(var sec: integer; var usec: integer);

procedure mycomp(x: double; y: double): integer;
begin
  if (x < y) then
    return -1;
  else
    return 1;
  end;
end;

procedure example9();
var c: color;
begin
  c := red;
  gettimeofday(errno, errno);
end;
