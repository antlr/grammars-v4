procedure Expr_Funcs is

   function Square (X : Integer) return Integer is (X * X);

   function Max (A, B : Integer) return Integer is
   begin
      if A > B then
         return A;
      else
         return B;
      end if;
   end Max;

   function Is_Even (N : Integer) return Boolean is
     (N mod 2 = 0)
   with Inline;

   R : Integer;
   B : Boolean;
begin
   R := Square (5);
   R := Max (R, 10);
   B := Is_Even (R);
end Expr_Funcs;
