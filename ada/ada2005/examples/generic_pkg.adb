package body generic_pkg is

   procedure Swap (A, B : in out Item) is
      Temp : Item;
   begin
      Temp := A;
      A := B;
      B := Temp;
   end Swap;

end generic_pkg;
