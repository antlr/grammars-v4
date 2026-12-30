function recur_fact (N : Integer) return Integer is
begin
   if N <= 1 then
      return 1;
   else
      return N * recur_fact (N - 1);
   end if;
end recur_fact;
