% A more elaborate example combining proc, case, if and recursion-style calls
declare Classify in
proc {Classify N}
   case N of
      0 then
         {Browse zero}
      [] 1 then
         {Browse one}
   else
      if N < 0 then
         {Browse negative}
      else
         {Browse many}
      end
   end
end
{Classify 0}
{Classify 1}
{Classify -5}
{Classify 7}
