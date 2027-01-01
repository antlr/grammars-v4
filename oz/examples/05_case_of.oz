% case/of pattern matching over a list, with the [] alternative separator
local L in
   L = 1|2|nil
   case L of
      nil then
         {Browse empty}
      [] H|T then
         {Browse H}
         {Browse T}
   else
      {Browse other}
   end
end
