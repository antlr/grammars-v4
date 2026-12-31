package body protected_buffer is

   protected body Buffer is

      entry Put (Item : in Integer) when not Has_Value is
      begin
         Value := Item;
         Has_Value := True;
      end Put;

      entry Get (Item : out Integer) when Has_Value is
      begin
         Item := Value;
         Has_Value := False;
      end Get;

   end Buffer;

end protected_buffer;
