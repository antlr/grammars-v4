MODULE Main EXPORTS Main;

IMPORT IO, Fmt;
FROM Stack IMPORT T;

VAR
  s: T;
  x: INTEGER := 0;

BEGIN
  IO.Put("Hello, Modula-3\n");
  x := x + 1;
  IO.Put(Fmt.Int(x) & "\n");
END Main.
