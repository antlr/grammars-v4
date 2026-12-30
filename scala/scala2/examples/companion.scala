package example.companion

class Point private (val x: Int, val y: Int) {
  def plus(other: Point): Point = Point(x + other.x, y + other.y)
  override def toString: String = s"($x, $y)"
}

object Point {
  val origin: Point = new Point(0, 0)

  def apply(x: Int, y: Int): Point = new Point(x, y)

  def unapply(p: Point): Option[(Int, Int)] = Some((p.x, p.y))
}

object CompanionDemo {
  def main(args: Array[String]): Unit = {
    val p1 = Point(1, 2)
    val p2 = Point(3, 4)
    p1.plus(p2) match {
      case Point(x, y) => println("sum is " + x + ", " + y)
    }
  }
}
