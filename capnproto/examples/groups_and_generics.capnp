@0xa3f1c2d4e5b60718;

struct Shape {
  label @0 :Text;

  kind :union {
    circle @1 :Circle;
    rectangle @2 :Rectangle;
    empty @3 :Void;
  }

  struct Circle {
    radius @0 :Float32;
  }

  struct Rectangle {
    width @0 :Float32;
    height @1 :Float32;
  }

  bounds :group {
    minX @4 :Float32;
    minY @5 :Float32;
    maxX @6 :Float32;
    maxY @7 :Float32;
  }

  enum Color {
    red @0;
    green @1;
    blue @2;
    custom @3;
  }

  color @8 :Color = custom;
  tags @9 :List(Text) = ["unit", "demo"];
}

const palette :List(Shape.Color) = [red, green, blue];
