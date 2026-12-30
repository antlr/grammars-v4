% typedef'd struct type, used like a constructor.
typedef struct { x, y, label } Point_Type;

variable origin = @Point_Type;
origin.x = 0;
origin.y = 0;
origin.label = "origin";
