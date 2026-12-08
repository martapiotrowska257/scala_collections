// Lotto: Draw N different random numbers from the set 1..M.
// Example:
// scala> lotto(6, 49)
// res0: List[Int] = List(23, 1, 17, 33, 21, 37)
//
// Każdy wariant korzysta z odpowiadających mu wariantów funkcji range (P22) i randomSelect (P23).

// Funkcje zwracają Option: Some(wylosowane liczby) albo None ("nic"),
// gdy nie da się wylosować n różnych liczb ze zbioru 1..m (n < 0 lub n > m).

import scala.util.Random

// 1. Rekurencja
def lottoRec(n: Int, m: Int): Option[List[Int]] = {
  if (n < 0 || n > m) None
  else Some(randomSelectRec(n, rangeRec(1, m)))
}

// 2. Rekurencja ogonowa
def lottoTailRec(n: Int, m: Int, seed: Int): Option[List[Int]] = {
  (n, m) match {
    case (n, m) if (n < 0 || n > m) => None
    case (n, m)                     => Some(randomSelectTailRec(n, rangeTailRec(1, m), seed))
  }
}

// 3. Dopasowanie wzorca
def lottoMatch(n: Int, m: Int): Option[List[Int]] = {
  (n, m) match {
    case (n, m) if (n < 0 || n > m) => None
    case (n, m)                     => Some(randomSelectMatch(n, rangeMatch(1, m)))
  }
}

// 4. Kolekcje
def lottoColl(n: Int, m: Int): Option[List[Int]] = {
  Option.when(n >= 0 && n <= m)(Random.shuffle((1 to m).toList).take(n))
}

@main def p24(): Unit = {
  List((6, 49), (7, 5)).map((n, m) =>
    println(s"Lotto: $n z $m")
    println(s"  rekurencja:         ${lottoRec(n, m)}")
    println(s"  rekurencja ogonowa: ${lottoTailRec(n, m, System.nanoTime().toInt)}")
    println(s"  dopasowanie wzorca: ${lottoMatch(n, m)}")
    println(s"  kolekcje:           ${lottoColl(n, m)}")
  )
}
