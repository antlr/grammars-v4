procedure proc_exceptions is
   My_Error : exception;
begin
   begin
      raise My_Error;
   exception
      when My_Error =>
         null;
      when others =>
         null;
   end;
exception
   when others =>
      null;
end proc_exceptions;
