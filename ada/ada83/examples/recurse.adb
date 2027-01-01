function recurse (N : Integer) return Integer is
begin
    if N <= 1 then
        return 1;
    else
        return N * recurse (N - 1);
    end if;
end recurse;
