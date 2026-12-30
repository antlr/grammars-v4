% Struct creation via the struct { ... } form and field access.
variable point = struct { x, y };
point.x = 3;
point.y = 4;

define distance(p)
{
   return p.x * p.x + p.y * p.y;
}
