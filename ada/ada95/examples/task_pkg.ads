package task_pkg is

   task type Worker is
      entry Start;
      entry Stop;
   end Worker;

end task_pkg;
