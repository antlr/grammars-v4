package body task1 is

    task body Buffer is
        Value : Integer := 0;
    begin
        loop
            accept Put (Item : Integer) do
                Value := Item;
            end Put;
        end loop;
    end Buffer;

end task1;
