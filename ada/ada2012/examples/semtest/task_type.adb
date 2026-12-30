procedure Task_Type is

   task type Worker is
      entry Start (Id : Integer);
      entry Finish;
   end Worker;

   task body Worker is
      My_Id : Integer;
   begin
      accept Start (Id : Integer) do
         My_Id := Id;
      end Start;

      accept Finish do
         null;
      end Finish;
   end Worker;

   W : Worker;
begin
   W.Start (1);
   W.Finish;
end Task_Type;
