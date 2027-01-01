procedure loop_case is
   Total : Integer := 0;
begin
   for I in 1 .. 10 loop
      Total := Total + I;
   end loop;

   while Total > 0 loop
      Total := Total - 1;
   end loop;

   case Total is
      when 0 =>
         null;
      when others =>
         null;
   end case;

   loop
      exit;
   end loop;
end loop_case;
