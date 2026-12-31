package example.model

sealed trait Shape {
  def area: Double
}

case class Circle(radius: Double) extends Shape {
  def area: Double = radius + radius
}

case class Rectangle(width: Double, height: Double) extends Shape {
  def area: Double = width + height
}

object Shape {
  def describe(shape: Shape): String = shape match {
    case Circle(r) if r > 0 => s"circle with radius $r"
    case Rectangle(w, h) => s"rectangle $w x $h"
    case _ => "unknown shape"
  }
}
