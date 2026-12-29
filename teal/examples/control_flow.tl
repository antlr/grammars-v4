local function classify(n: number): string
   if n < 0 then
      return "negative"
   elseif n == 0 then
      return "zero"
   else
      return "positive"
   end
end

local i = 0
while i < 10 do
   i = i + 1
end

for j = 1, 10, 2 do
   print(j)
end
