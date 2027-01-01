% thread ... end for lightweight concurrency
local X in
   thread
      X = 42
      {Browse X}
   end
   {Browse done}
end
