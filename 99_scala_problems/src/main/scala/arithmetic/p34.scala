// Calculate Euler’s totient function ϕ(m).
// Euler’s so-called totient function ϕ(m) is defined as the number of positive integers r(1<=r<=m) that are coprime to m.
// scala> 10.totient
// res0: Int = 4
//
// Uwaga: zamiast metody na Int (np. 7.isPrime), która wymagałaby klasy z niejawną konwersją,
// rozwiązania są zwykłymi funkcjami (np. isPrime(7)).
// Każdy wariant korzysta z odpowiadającego mu wariantu funkcji isCoprime z P33.

import scala.annotation.tailrec

// 1. Rekurencja
// Przedział [lo, hi] dzielimy na połowy - głębokość rekurencji to ok. log2(m),
// dzięki czemu nawet dla dużego m (np. 10090 w P38) nie przepełniamy stosu.
def totientRec(m: Int): Int = {
  def count(lo: Int, hi: Int): Int = {
    if (lo > hi) 0
    else if (lo == hi) (if (isCoprimeRec(lo, m)) 1 else 0)
    else count(lo, (lo + hi) / 2) + count((lo + hi) / 2 + 1, hi)
  }
  count(1, m)
}

// 2. Rekurencja ogonowa
def totientTailRec(m: Int): Int = {
  @tailrec
  def helper(r: Int, acc: Int): Int = {
    r match {
      case r if (r > m)                  => acc
      case r if (isCoprimeTailRec(r, m)) => helper(r + 1, acc + 1)
      case r                             => helper(r + 1, acc)
    }
  }
  helper(1, 0)
}

// 3. Dopasowanie wzorca (podział przedziału na połowy, jak w wariancie 1)
def totientMatch(m: Int): Int = {
  def count(lo: Int, hi: Int): Int = {
    (lo, hi) match {
      case (lo, hi) if (lo > hi) => 0
      case (lo, hi) if (lo == hi) =>
        isCoprimeMatch(lo, m) match {
          case true  => 1
          case false => 0
        }
      case (lo, hi) => count(lo, (lo + hi) / 2) + count((lo + hi) / 2 + 1, hi)
    }
  }
  count(1, m)
}

// 4. Kolekcje
def totientColl(m: Int): Int = {
  (1 to m).count(r => isCoprimeColl(r, m))
}

@main def p34(): Unit = {
  println("ϕ(10)")
  println(s"rekurencja:         ${totientRec(10)}")
  println(s"rekurencja ogonowa: ${totientTailRec(10)}")
  println(s"dopasowanie wzorca: ${totientMatch(10)}")
  println(s"kolekcje:           ${totientColl(10)}")
}
