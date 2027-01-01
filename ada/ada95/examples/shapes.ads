package shapes is

   type Shape is tagged
      record
         X : Integer;
         Y : Integer;
      end record;

   procedure Move (S : in out Shape);

   type Circle is new Shape with
      record
         Radius : Integer;
      end record;

   procedure Draw (C : Circle);

end shapes;
