// Determine the prime factors of a given positive integer (2).
// Construct a list containing the prime factors and their multiplicity.
// scala> 315.primeFactorMultiplicity
// res0: List[(Int, Int)] = List((3,2), (5,1), (7,1))
// Alternately, use a Map for the result.
// scala> 315.primeFactorMultiplicity
// res0: Map[Int,Int] = Map(3 -> 2, 5 -> 1, 7 -> 1)
//
// Uwaga: zamiast metody na Int (np. 7.isPrime), która wymagałaby klasy z niejawną konwersją,
// rozwiązania są zwykłymi funkcjami (np. isPrime(7)).
// Każdy wariant korzysta z odpowiadającego mu wariantu funkcji primeFactors z P35.

import scala.annotation.tailrec

// 1. Rekurencja
def primeFactorMultiplicityRec(n: Int): List[(Int, Int)] = {
  def helper(factors: List[Int]): List[(Int, Int)] = {
    if (factors.isEmpty) Nil
    else {
      val (same, rest) = factors.span(_ == factors.head)
      (factors.head, same.length) :: helper(rest)
    }
  }
  helper(primeFactorsRec(n))
}

// 2. Rekurencja ogonowa
def primeFactorMultiplicityTailRec(n: Int): List[(Int, Int)] = {
  @tailrec
  def helper(factors: List[Int], acc: List[(Int, Int)]): List[(Int, Int)] = {
    (factors, acc) match {
      case (Nil, _)                             => acc.reverse
      case (f :: t, (p, k) :: rest) if (f == p) => helper(t, (p, k + 1) :: rest)
      case (f :: t, _)                          => helper(t, (f, 1) :: acc)
    }
  }
  helper(primeFactorsTailRec(n), Nil)
}

// 3. Dopasowanie wzorca
def primeFactorMultiplicityMatch(n: Int): List[(Int, Int)] = {
  def helper(factors: List[Int]): List[(Int, Int)] = {
    factors match {
      case Nil => Nil
      case f :: t =>
        helper(t) match {
          case (p, k) :: rest if (p == f) => (p, k + 1) :: rest
          case rest                       => (f, 1) :: rest
        }
    }
  }
  helper(primeFactorsMatch(n))
}

// 4. Kolekcje (wynik w postaci mapy)
def primeFactorMultiplicityColl(n: Int): Map[Int, Int] = {
  primeFactorsColl(n).groupMapReduce(identity)(_ => 1)(_ + _)
}

@main def p36(): Unit = {
  println("Czynniki pierwsze 315 z krotnościami")
  println(s"rekurencja:         ${primeFactorMultiplicityRec(315)}")
  println(s"rekurencja ogonowa: ${primeFactorMultiplicityTailRec(315)}")
  println(s"dopasowanie wzorca: ${primeFactorMultiplicityMatch(315)}")
  println(s"kolekcje:           ${primeFactorMultiplicityColl(315)}")
}
