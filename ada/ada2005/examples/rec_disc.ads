package rec_disc is

   type Buffer (Size : Integer) is record
      Data  : Integer;
      Count : Integer;
   end record;

   type Counter is private;

private

   type Counter is record
      Value : Integer;
   end record;

end rec_disc;
