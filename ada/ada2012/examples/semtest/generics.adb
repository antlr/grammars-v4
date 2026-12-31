procedure Generics is

   generic
      type Element_Type is private;
      Default : Element_Type;
   package Boxes is
      type Box is record
         Value : Element_Type := Default;
      end record;

      function Get (B : Box) return Element_Type;
      procedure Set (B : in out Box; V : Element_Type);
   end Boxes;

   package body Boxes is
      function Get (B : Box) return Element_Type is
      begin
         return B.Value;
      end Get;

      procedure Set (B : in out Box; V : Element_Type) is
      begin
         B.Value := V;
      end Set;
   end Boxes;

   package Int_Boxes is new Boxes (Element_Type => Integer, Default => 0);

   Box1 : Int_Boxes.Box;
   N    : Integer;
begin
   Int_Boxes.Set (Box1, 42);
   N := Int_Boxes.Get (Box1);
end Generics;
