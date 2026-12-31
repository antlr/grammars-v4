procedure Control_Flow is

   type Int_Array is array (1 .. 5) of Integer;

   function All_Positive (A : Int_Array) return Boolean is
      Result : Boolean := True;
   begin
      for I in A'Range loop
         if A (I) <= 0 then
            Result := False;
         end if;
      end loop;
      return Result;
   end All_Positive;

   function Any_Zero (A : Int_Array) return Boolean is
      Result : Boolean := False;
   begin
      for I in A'Range loop
         if A (I) = 0 then
            Result := True;
         end if;
      end loop;
      return Result;
   end Any_Zero;

   Values : Int_Array := (1, 2, 3, 4, 5);
   Total  : Integer := 0;
   Flag   : Boolean;

   function Extended_Sum (A : Int_Array) return Integer is
   begin
      return Result : Integer := 0 do
         for I in A'Range loop
            Result := Result + A (I);
         end loop;
      end return;
   end Extended_Sum;

begin
   for I in Values'Range loop
      case Values (I) is
         when 1 .. 2 =>
            Total := Total + 1;
         when 3 =>
            Total := Total + 3;
         when others =>
            Total := Total + 10;
      end case;
   end loop;

   Flag := All_Positive (Values);
   Flag := Any_Zero (Values);
   Total := Extended_Sum (Values);

   declare
      I : Integer := 0;
   begin
      while I < 5 loop
         I := I + 1;
         exit when I = 3;
      end loop;
   end;
end Control_Flow;
