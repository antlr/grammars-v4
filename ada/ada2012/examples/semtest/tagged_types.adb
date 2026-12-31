procedure Tagged_Types is

   type Shape is tagged record
      Name : Integer;
   end record;

   function Area (S : Shape) return Float is
   begin
      return 0.0;
   end Area;

   type Circle is new Shape with record
      Radius : Float;
   end record;

   overriding function Area (S : Circle) return Float is
   begin
      return 3.14159 * S.Radius * S.Radius;
   end Area;

   C : Circle := (Name => 1, Radius => 2.0);
   A : Float;
begin
   A := Area (C);
end Tagged_Types;
