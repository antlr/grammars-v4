procedure exc_demo is
   Divisor : Integer := 0;
   Result  : Integer;
begin
   Result := 10 / Divisor;
exception
   when Constraint_Error =>
      Result := -1;
   when others =>
      Result := -2;
end exc_demo;
