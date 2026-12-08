// Goldbach’s conjecture.
// Goldbach’s conjecture says that every positive even number greater than 2 is the sum of two prime numbers. E.g. 28=5+23. It is one of the most famous facts in number theory that has not been proved to be correct in the general case. It has been numerically confirmed up to very large numbers (much larger than Scala’s Int can represent). Write a function to find the two prime numbers that sum up to a given even integer.
// scala> 28.goldbach
// res0: (Int, Int) = (5,23)
//
// Uwaga: zamiast metody na Int (np. 28.goldbach), która wymagałaby klasy z niejawną konwersją,
// rozwiązania są zwykłymi funkcjami (np. goldbach(28)).
// Każdy wariant korzysta z odpowiadającego mu wariantu funkcji isPrime z P31.

import scala.annotation.tailrec

// Funkcje zwracają Option: Some((p, q)) albo None ("nic"), gdy n nie jest liczbą parzystą większą od 2
// (lub gdyby rozkład nie istniał).

// 1. Rekurencja
def goldbachRec(n: Int): Option[(Int, Int)] = {
  def helper(p: Int): Option[(Int, Int)] = {
    if (p > n / 2) None
    else if (isPrimeRec(p) && isPrimeRec(n - p)) Some((p, n - p))
    else helper(p + 1)
  }
  if (n <= 2 || n % 2 != 0) None
  else helper(2)
}

// 2. Rekurencja ogonowa
def goldbachTailRec(n: Int): Option[(Int, Int)] = {
  @tailrec
  def helper(p: Int): Option[(Int, Int)] = {
    p match {
      case p if (p > n / 2)                                 => None
      case p if (isPrimeTailRec(p) && isPrimeTailRec(n - p)) => Some((p, n - p))
      case p                                                => helper(p + 1)
    }
  }
  n match {
    case n if (n <= 2 || n % 2 != 0) => None
    case _                           => helper(2)
  }
}

// 3. Dopasowanie wzorca
def goldbachMatch(n: Int): Option[(Int, Int)] = {
  def helper(p: Int): Option[(Int, Int)] = {
    (isPrimeMatch(p), isPrimeMatch(n - p)) match {
      case _ if (p > n / 2) => None
      case (true, true)     => Some((p, n - p))
      case _                => helper(p + 1)
    }
  }
  n match {
    case n if (n <= 2 || n % 2 != 0) => None
    case _                           => helper(2)
  }
}

// 4. Kolekcje
def goldbachColl(n: Int): Option[(Int, Int)] = {
  (2 to n / 2)
    .find(p => n > 2 && n % 2 == 0 && isPrimeColl(p) && isPrimeColl(n - p))
    .map(p => (p, n - p))
}

@main def p40(): Unit = {
  List(28, 27).map(n =>
    println(s"Hipoteza Goldbacha dla $n")
    println(s"  rekurencja:         ${goldbachRec(n)}")
    println(s"  rekurencja ogonowa: ${goldbachTailRec(n)}")
    println(s"  dopasowanie wzorca: ${goldbachMatch(n)}")
    println(s"  kolekcje:           ${goldbachColl(n)}")
  )
}
