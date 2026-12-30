% case/of matching record patterns, mixing features and nested records
declare Describe in
proc {Describe Shape}
   case Shape of
      circle(radius: R) then
         {Browse R}
      [] rect(width: W height: H) then
         {Browse W}
         {Browse H}
   else
      {Browse unknown}
   end
end
{Describe circle(radius: 10)}
{Describe rect(width: 3 height: 4)}
{Describe triangle(a: 1 b: 2 c: 3)}
