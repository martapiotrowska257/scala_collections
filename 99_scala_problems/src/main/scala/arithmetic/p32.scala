// Determine the greatest common divisor of two positive integer numbers.
// Use Euclid’s algorithm.
// scala> gcd(36, 63)
// res0: Int = 9

import scala.annotation.tailrec

// 1. Rekurencja (algorytm Euklidesa z resztą z dzielenia)
def gcdRec(a: Int, b: Int): Int = {
  if (b == 0) a
  else gcdRec(b, a % b)
}

// 2. Rekurencja ogonowa
def gcdTailRec(a: Int, b: Int): Int = {
  @tailrec
  def helper(a: Int, b: Int): Int = {
    (a, b) match {
      case (a, 0) => a
      case (a, b) => helper(b, a % b)
    }
  }
  helper(a, b)
}

// 3. Dopasowanie wzorca (algorytm Euklidesa z odejmowaniem)
def gcdMatch(a: Int, b: Int): Int = {
  (a, b) match {
    case (a, 0)            => a
    case (0, b)            => b
    case (a, b) if (a > b) => gcdMatch(a - b, b)
    case (a, b)            => gcdMatch(a, b - a)
  }
}

// 4. Kolekcje
def gcdColl(a: Int, b: Int): Int = {
  Iterator
    .iterate((a, b))((x, y) => (y, x % y))
    .dropWhile((_, y) => y != 0)
    .next()
    ._1
}

@main def p32(): Unit = {
  println("gcd(36, 63)")
  println(s"rekurencja:         ${gcdRec(36, 63)}")
  println(s"rekurencja ogonowa: ${gcdTailRec(36, 63)}")
  println(s"dopasowanie wzorca: ${gcdMatch(36, 63)}")
  println(s"kolekcje:           ${gcdColl(36, 63)}")
}
