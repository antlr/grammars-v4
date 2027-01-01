package tagged_rec is

   type Shape is tagged record
      Name : Integer;
   end record;

   procedure Draw (Self : Shape);

end tagged_rec;
