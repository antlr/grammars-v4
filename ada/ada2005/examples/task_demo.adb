package body task_demo is

   task body Worker is
   begin
      accept Start do
         null;
      end Start;
      accept Stop do
         null;
      end Stop;
   end Worker;

end task_demo;
