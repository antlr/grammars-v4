procedure Protected_Obj is

   protected Counter is
      entry Increment;
      function Value return Integer;
   private
      Count : Integer := 0;
   end Counter;

   protected body Counter is
      entry Increment when True is
      begin
         Count := Count + 1;
      end Increment;

      function Value return Integer is
      begin
         return Count;
      end Value;
   end Counter;

   N : Integer;
begin
   Counter.Increment;
   Counter.Increment;
   N := Counter.Value;
end Protected_Obj;
