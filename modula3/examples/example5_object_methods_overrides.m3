MODULE Shapes;

TYPE
  Shape = OBJECT
    name: TEXT := "shape";
  METHODS
    area(): REAL;
    describe(): TEXT;
  END;

  Circle = Shape OBJECT
    radius: REAL;
  OVERRIDES
    area := CircleArea;
    describe := CircleDescribe;
  END;

PROCEDURE CircleArea(self: Circle): REAL =
  BEGIN
    RETURN 3 * self.radius * self.radius;
  END CircleArea;

PROCEDURE CircleDescribe(self: Circle): TEXT =
  BEGIN
    RETURN self.name;
  END CircleDescribe;

VAR
  c: Circle;
  a: REAL;

BEGIN
  c := NEW(Circle, radius := 2.0);
  a := c.area();
END Shapes.
