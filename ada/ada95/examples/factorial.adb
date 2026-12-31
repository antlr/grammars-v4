function factorial (n : Integer) return Integer is
begin
   if n <= 1 then
      return 1;
   else
      return n * factorial (n - 1);
   end if;
end factorial;
