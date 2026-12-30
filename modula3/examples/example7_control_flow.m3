MODULE Control;

VAR
  i, total: INTEGER;

BEGIN
  total := 0;

  IF i = 0 THEN
    total := 1;
  ELSIF i = 1 THEN
    total := 2;
  ELSE
    total := 3;
  END;

  WHILE i < 10 DO
    i := i + 1;
  END;

  FOR j := 0 TO 9 BY 1 DO
    total := total + j;
  END;

  REPEAT
    i := i - 1;
  UNTIL i = 0;

  LOOP
    IF total > 100 THEN
      EXIT;
    END;
    total := total + 1;
  END;

  CASE i OF
  | 0, 1 : total := 0;
  | 2 .. 5 : total := 1;
  ELSE
    total := 2;
  END;
END Control.
