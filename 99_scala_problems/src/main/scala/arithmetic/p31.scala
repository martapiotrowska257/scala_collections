// Determine whether a given integer number is prime.
// scala> 7.isPrime
// res0: Boolean = true
//
// Uwaga: zamiast metody na Int (np. 7.isPrime), która wymagałaby klasy z niejawną konwersją,
// rozwiązania są zwykłymi funkcjami (np. isPrime(7)).

import scala.annotation.tailrec

// 1. Rekurencja
def isPrimeRec(n: Int): Boolean = {
  def noDivisorFrom(d: Int): Boolean = {
    if (d * d > n) true
    else if (n % d == 0) false
    else noDivisorFrom(d + 1)
  }
  n >= 2 && noDivisorFrom(2)
}

// 2. Rekurencja ogonowa
def isPrimeTailRec(n: Int): Boolean = {
  @tailrec
  def helper(d: Int): Boolean = {
    d match {
      case d if (d * d > n)  => true
      case d if (n % d == 0) => false
      case d                 => helper(d + 1)
    }
  }
  n match {
    case n if (n < 2) => false
    case _            => helper(2)
  }
}

// 3. Dopasowanie wzorca
def isPrimeMatch(n: Int): Boolean = {
  def oddDivisorFrom(d: Int): Boolean = {
    d match {
      case d if (d * d > n)  => false
      case d if (n % d == 0) => true
      case d                 => oddDivisorFrom(d + 2)
    }
  }
  n match {
    case n if (n < 2)      => false
    case 2 | 3             => true
    case n if (n % 2 == 0) => false
    case _                 => !oddDivisorFrom(3)
  }
}

// 4. Kolekcje
def isPrimeColl(n: Int): Boolean = {
  n >= 2 && Iterator.from(2).takeWhile(d => d * d <= n).forall(d => n % d != 0)
}

@main def p31(): Unit = {
  val numbers = List(1, 2, 7, 9, 97, 7829)
  println(
    numbers
      .map(n =>
        s"$n: rekurencja = ${isPrimeRec(n)}, rekurencja ogonowa = ${isPrimeTailRec(n)}, " +
          s"dopasowanie wzorca = ${isPrimeMatch(n)}, kolekcje = ${isPrimeColl(n)}"
      )
      .mkString("\n")
  )
}
