package body prot_demo is

   protected body Guard is

      entry Seize when not Locked is
      begin
         Locked := True;
      end Seize;

      procedure Release is
      begin
         Locked := False;
      end Release;

   end Guard;

end prot_demo;
