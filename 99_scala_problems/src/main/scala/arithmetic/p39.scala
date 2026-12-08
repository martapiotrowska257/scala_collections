// A list of prime numbers.
// Given a range of integers by its lower and upper limit, construct a list of all prime numbers in that range.
// scala> listPrimesinRange(7 to 31)
// res0: List[Int] = List(7, 11, 13, 17, 19, 23, 29, 31)
//
// Zakres podajemy jako dolną i górną granicę (włącznie).
// Każdy wariant korzysta z odpowiadającego mu wariantu funkcji isPrime z P31.

import scala.annotation.tailrec

// 1. Rekurencja
def listPrimesInRangeRec(lower: Int, upper: Int): List[Int] = {
  if (lower > upper) Nil
  else if (isPrimeRec(lower)) lower :: listPrimesInRangeRec(lower + 1, upper)
  else listPrimesInRangeRec(lower + 1, upper)
}

// 2. Rekurencja ogonowa (idziemy od górnej granicy - wynik nie wymaga odwracania)
def listPrimesInRangeTailRec(lower: Int, upper: Int): List[Int] = {
  @tailrec
  def helper(k: Int, acc: List[Int]): List[Int] = {
    k match {
      case k if (k < lower)        => acc
      case k if (isPrimeTailRec(k)) => helper(k - 1, k :: acc)
      case k                       => helper(k - 1, acc)
    }
  }
  helper(upper, Nil)
}

// 3. Dopasowanie wzorca
def listPrimesInRangeMatch(lower: Int, upper: Int): List[Int] = {
  (lower, upper) match {
    case (l, u) if (l > u)         => Nil
    case (l, u) if (isPrimeMatch(l)) => l :: listPrimesInRangeMatch(l + 1, u)
    case (l, u)                    => listPrimesInRangeMatch(l + 1, u)
  }
}

// 4. Kolekcje
def listPrimesInRangeColl(lower: Int, upper: Int): List[Int] = {
  (lower to upper).filter(isPrimeColl).toList
}

@main def p39(): Unit = {
  println("Liczby pierwsze z zakresu 7..31")
  println(s"rekurencja:         ${listPrimesInRangeRec(7, 31)}")
  println(s"rekurencja ogonowa: ${listPrimesInRangeTailRec(7, 31)}")
  println(s"dopasowanie wzorca: ${listPrimesInRangeMatch(7, 31)}")
  println(s"kolekcje:           ${listPrimesInRangeColl(7, 31)}")
}
