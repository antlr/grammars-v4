procedure loops_cases is
   Total : Integer := 0;
   I     : Integer := 0;
begin
   for J in 1 .. 10 loop
      Total := Total + J;
   end loop;

   while I < 5 loop
      I := I + 1;
   end loop;

   loop
      exit when I = 0;
      I := I - 1;
   end loop;

   case Total is
      when 0 =>
         null;
      when 1 .. 10 =>
         Total := Total + 1;
      when others =>
         Total := 0;
   end case;
end loops_cases;
