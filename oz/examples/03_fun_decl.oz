% A function declaration whose result is the value of its final expression
declare Square in
fun {Square X}
   X * X
end
local R in
   R = {Square 5}
   {Browse R}
end
