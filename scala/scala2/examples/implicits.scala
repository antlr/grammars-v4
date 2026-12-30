package example.implicits

trait Show[A] {
  def show(a: A): String
}

object Show {
  implicit val intShow: Show[Int] = new Show[Int] {
    def show(a: Int): String = a.toString
  }

  implicit val stringShow: Show[String] = new Show[String] {
    def show(a: String): String = a
  }

  def display[A](value: A)(implicit ev: Show[A]): String = ev.show(value)
}

class RichNumber(val value: Int) {
  def double: Int = value + value
}

object Implicits {
  implicit def intToRich(value: Int): RichNumber = new RichNumber(value)

  def run(): Unit = {
    val n = 5
    println(n.double)
  }
}
