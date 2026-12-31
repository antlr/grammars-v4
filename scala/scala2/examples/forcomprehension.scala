package example.collections

object Primes {
  def isPrime(n: Int): Boolean = {
    (2 until n).forall(d => n % d != 0)
  }

  def primesBelow(limit: Int): Seq[Int] = {
    for {
      n <- 2 until limit
      if isPrime(n)
    } yield n
  }

  def pairs(xs: List[Int], ys: List[Int]): List[(Int, Int)] = {
    for {
      x <- xs
      y <- ys
      if x != y
    } yield (x, y)
  }
}
