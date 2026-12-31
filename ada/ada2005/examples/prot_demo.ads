package prot_demo is

   protected type Guard is
      entry Seize;
      procedure Release;
   private
      Locked : Boolean := False;
   end Guard;

end prot_demo;
