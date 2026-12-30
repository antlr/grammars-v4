procedure Exceptions is

   Division_Error : exception;

   function Safe_Div (A, B : Integer) return Integer is
   begin
      if B = 0 then
         raise Division_Error with "division by zero";
      end if;
      return A / B;
   exception
      when Constraint_Error =>
         return 0;
   end Safe_Div;

   Result : Integer;
begin
   begin
      Result := Safe_Div (10, 0);
   exception
      when E : Division_Error =>
         Result := -1;
      when others =>
         Result := -2;
   end;

   Result := Safe_Div (10, 2);
end Exceptions;
