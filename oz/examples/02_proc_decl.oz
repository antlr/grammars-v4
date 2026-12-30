/* A simple procedure declaration and a call to it */
declare Add3 in
proc {Add3 X Y Z}
   local Sum in
      Sum = X
      {Browse Sum}
   end
end
{Add3 1 2 3}
