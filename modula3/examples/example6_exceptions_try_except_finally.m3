MODULE Excep;

EXCEPTION
  BadValue(INTEGER);
  NotFound;

PROCEDURE Check(x: INTEGER) =
  BEGIN
    IF x < 0 THEN
      RAISE BadValue(x);
    END;
  END Check;

VAR
  n: INTEGER := -1;

BEGIN
  TRY
    Check(n);
  EXCEPT
  | BadValue(v) => n := 0;
  | NotFound => n := -2;
  END;

  TRY
    Check(n);
  FINALLY
    n := 1;
  END;
END Excep.
