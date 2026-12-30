package example.generic

trait Container[A] {
  def get: A
  def map[B](f: A => B): Container[B]
}

class Box[A](value: A) extends Container[A] {
  def get: A = value
  def map[B](f: A => B): Container[B] = new Box(f(value))
}

class Bounded[A <: Ordered[A]](val value: A) {
  def isGreater(other: A): Boolean = value > other
}

object Generics {
  def firstOrElse[A](xs: List[A], default: A): A = xs match {
    case head :: _ => head
    case Nil => default
  }
}
