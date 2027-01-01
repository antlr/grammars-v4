package priv_pkg is

   type Stack_Type is private;

   procedure Push (Item : Integer);

private

   type Stack_Type is
      record
         Top : Integer := 0;
      end record;

end priv_pkg;
