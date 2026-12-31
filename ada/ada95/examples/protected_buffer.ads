package protected_buffer is

   protected type Buffer is
      entry Put (Item : in Integer);
      entry Get (Item : out Integer);
   private
      Value : Integer;
      Has_Value : Boolean := False;
   end Buffer;

end protected_buffer;
