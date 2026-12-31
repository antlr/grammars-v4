procedure excproc (N : Integer) is
    Zero_Error : exception;
begin
    if N = 0 then
        raise Zero_Error;
    end if;
exception
    when Zero_Error =>
        null;
    when others =>
        null;
end excproc;
