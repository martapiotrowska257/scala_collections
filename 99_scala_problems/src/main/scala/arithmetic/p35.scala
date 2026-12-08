// Determine the prime factors of a given positive integer. 
// Construct a flat list containing the prime factors in ascending order.
// scala> 315.primeFactors
// res0: List[Int] = List(3, 3, 5, 7)
//
// Uwaga: zamiast metody na Int (np. 7.isPrime), która wymagałaby klasy z niejawną konwersją,
// rozwiązania są zwykłymi funkcjami (np. isPrime(7)).

import scala.annotation.tailrec

// 1. Rekurencja
def primeFactorsRec(n: Int): List[Int] = {
  def helper(n: Int, d: Int): List[Int] = {
    if (n < 2) Nil
    else if (d * d > n) List(n)
    else if (n % d == 0) d :: helper(n / d, d)
    else helper(n, d + 1)
  }
  helper(n, 2)
}

// 2. Rekurencja ogonowa
def primeFactorsTailRec(n: Int): List[Int] = {
  @tailrec
  def helper(n: Int, d: Int, acc: List[Int]): List[Int] = {
    n match {
      case n if (n < 2)      => acc.reverse
      case n if (d * d > n)  => (n :: acc).reverse
      case n if (n % d == 0) => helper(n / d, d, d :: acc)
      case n                 => helper(n, d + 1, acc)
    }
  }
  helper(n, 2, Nil)
}

// 3. Dopasowanie wzorca
def primeFactorsMatch(n: Int): List[Int] = {
  def helper(n: Int, d: Int): List[Int] = {
    (n, d) match {
      case (n, _) if (n < 2)      => Nil
      case (n, d) if (d * d > n)  => n :: Nil
      case (n, d) if (n % d == 0) => d :: helper(n / d, d)
      case (n, d)                 => helper(n, d + 1)
    }
  }
  helper(n, 2)
}

// 4. Kolekcje (dzielniki pierwsze n, każdy powtórzony tyle razy, ile razy dzieli n)
def primeFactorsColl(n: Int): List[Int] = {
  (2 to n)
    .filter(p => n % p == 0 && isPrimeColl(p))
    .flatMap(p => List.fill(Iterator.iterate(n)(_ / p).takeWhile(_ % p == 0).size)(p))
    .toList
}

@main def p35(): Unit = {
  println("Czynniki pierwsze 315")
  println(s"rekurencja:         ${primeFactorsRec(315)}")
  println(s"rekurencja ogonowa: ${primeFactorsTailRec(315)}")
  println(s"dopasowanie wzorca: ${primeFactorsMatch(315)}")
  println(s"kolekcje:           ${primeFactorsColl(315)}")
}
