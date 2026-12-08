// A list of Goldbach compositions.
// Given a range of integers by its lower and upper limit, print a list of all even numbers and their Goldbach composition.
// scala> printGoldbachList(9 to 20)
// 10 = 3 + 7
// 12 = 5 + 7
// 14 = 3 + 11
// 16 = 3 + 13
// 18 = 5 + 13
// 20 = 3 + 17
// In most cases, if an even number is written as the sum of two prime numbers, one of them is very small.  Very rarely, the primes are both bigger than, say, 50.  Try to find out how many such cases there are in the range 2..3000.
// Example (minimum value of 50 for the primes):
// scala> printGoldbachListLimited(1 to 2000, 50)
// 992 = 73 + 919
// 1382 = 61 + 1321
// 1856 = 67 + 1789
// 1928 = 61 + 1867
//
// Zakres podajemy jako dolną i górną granicę (włącznie).
// Funkcja goldbachList...(lower, upper, limit) zwraca listę trójek (n, p, q), gdzie n = p + q
// i oba składniki są większe od limit; funkcje print... wypisują ją.
// Każdy wariant korzysta z odpowiadającego mu wariantu funkcji goldbach z P40.

import scala.annotation.tailrec

// 1. Rekurencja
def goldbachListRec(lower: Int, upper: Int, limit: Int): List[(Int, Int, Int)] = {
  if (lower > upper) Nil
  else {
    val rest  = goldbachListRec(lower + 1, upper, limit)
    val found = goldbachRec(lower).filter((p, _) => p > limit)
    if (found.isEmpty) rest
    else found.map((p, q) => (lower, p, q)).toList ++ rest
  }
}

def printTriplesRec(list: List[(Int, Int, Int)]): Unit = {
  if (list.nonEmpty) {
    val (n, p, q) = list.head
    println(s"$n = $p + $q")
    printTriplesRec(list.tail)
  }
}

def printGoldbachListRec(lower: Int, upper: Int): Unit =
  printTriplesRec(goldbachListRec(lower, upper, 0))

def printGoldbachListLimitedRec(lower: Int, upper: Int, limit: Int): Unit =
  printTriplesRec(goldbachListRec(lower, upper, limit))

// 2. Rekurencja ogonowa (idziemy od górnej granicy - wynik nie wymaga odwracania)
def goldbachListTailRec(lower: Int, upper: Int, limit: Int): List[(Int, Int, Int)] = {
  @tailrec
  def helper(k: Int, acc: List[(Int, Int, Int)]): List[(Int, Int, Int)] = {
    k match {
      case k if (k < lower) => acc
      case k =>
        goldbachTailRec(k) match {
          case Some((p, q)) if (p > limit) => helper(k - 1, (k, p, q) :: acc)
          case _                           => helper(k - 1, acc)
        }
    }
  }
  helper(upper, Nil)
}

@tailrec
def printTriplesTailRec(list: List[(Int, Int, Int)]): Unit = {
  list match {
    case Nil => ()
    case (n, p, q) :: t =>
      println(s"$n = $p + $q")
      printTriplesTailRec(t)
  }
}

def printGoldbachListTailRec(lower: Int, upper: Int): Unit =
  printTriplesTailRec(goldbachListTailRec(lower, upper, 0))

def printGoldbachListLimitedTailRec(lower: Int, upper: Int, limit: Int): Unit =
  printTriplesTailRec(goldbachListTailRec(lower, upper, limit))

// 3. Dopasowanie wzorca
def goldbachListMatch(lower: Int, upper: Int, limit: Int): List[(Int, Int, Int)] = {
  lower match {
    case l if (l > upper) => Nil
    case l =>
      goldbachMatch(l) match {
        case Some((p, q)) if (p > limit) => (l, p, q) :: goldbachListMatch(l + 1, upper, limit)
        case _                           => goldbachListMatch(l + 1, upper, limit)
      }
  }
}

def printTriplesMatch(list: List[(Int, Int, Int)]): Unit = {
  list match {
    case Nil => ()
    case (n, p, q) :: t =>
      println(s"$n = $p + $q")
      printTriplesMatch(t)
  }
}

def printGoldbachListMatch(lower: Int, upper: Int): Unit =
  printTriplesMatch(goldbachListMatch(lower, upper, 0))

def printGoldbachListLimitedMatch(lower: Int, upper: Int, limit: Int): Unit =
  printTriplesMatch(goldbachListMatch(lower, upper, limit))

// 4. Kolekcje
def goldbachListColl(lower: Int, upper: Int, limit: Int): List[(Int, Int, Int)] = {
  (lower to upper)
    .flatMap(n => goldbachColl(n).collect { case (p, q) if p > limit => (n, p, q) })
    .toList
}

def printTriplesColl(list: List[(Int, Int, Int)]): Unit = {
  println(list.map((n, p, q) => s"$n = $p + $q").mkString("\n"))
}

def printGoldbachListColl(lower: Int, upper: Int): Unit =
  printTriplesColl(goldbachListColl(lower, upper, 0))

def printGoldbachListLimitedColl(lower: Int, upper: Int, limit: Int): Unit =
  printTriplesColl(goldbachListColl(lower, upper, limit))

@main def p41(): Unit = {
  println("--- rekurencja: 9..20 ---")
  printGoldbachListRec(9, 20)
  println("--- rekurencja ogonowa: 9..20 ---")
  printGoldbachListTailRec(9, 20)
  println("--- dopasowanie wzorca: 9..20 ---")
  printGoldbachListMatch(9, 20)
  println("--- kolekcje: 9..20 ---")
  printGoldbachListColl(9, 20)

  println("--- rekurencja: 1..2000, limit 50 ---")
  printGoldbachListLimitedRec(1, 2000, 50)
  println("--- rekurencja ogonowa: 1..2000, limit 50 ---")
  printGoldbachListLimitedTailRec(1, 2000, 50)
  println("--- dopasowanie wzorca: 1..2000, limit 50 ---")
  printGoldbachListLimitedMatch(1, 2000, 50)
  println("--- kolekcje: 1..2000, limit 50 ---")
  printGoldbachListLimitedColl(1, 2000, 50)

  println("Liczba przypadków w zakresie 2..3000, gdy oba składniki > 50:")
  println(s"rekurencja:         ${goldbachListRec(2, 3000, 50).length}")
  println(s"rekurencja ogonowa: ${goldbachListTailRec(2, 3000, 50).length}")
  println(s"dopasowanie wzorca: ${goldbachListMatch(2, 3000, 50).length}")
  println(s"kolekcje:           ${goldbachListColl(2, 3000, 50).length}")
}
