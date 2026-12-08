// Find the Kth element of a list.
// By convention, the first element in the list is element 0.
// Example:
// scala> nth(2, List(1, 1, 2, 3, 5, 8))
// res0: Int = 2

import scala.annotation.tailrec

// Funkcje zwracają Option: Some(element) albo None ("nic"), gdy elementu o tym numerze nie ma.

// 1. Rekurencja
def nthRec[A](n: Int, list: List[A]): Option[A] = {
  if (n < 0 || list.isEmpty) None
  else if (n == 0) Some(list.head)
  else nthRec(n - 1, list.tail)
}

// 2. Rekurencja ogonowa
def nthTailRec[A](n: Int, list: List[A]): Option[A] = {
  @tailrec
  def helper(k: Int, curr: List[A]): Option[A] = {
    (k, curr) match {
      case (0, h :: _)          => Some(h)
      case (k, _ :: t) if (k > 0) => helper(k - 1, t)
      case _                    => None
    }
  }
  helper(n, list)
}

// 3. Dopasowanie wzorca
def nthMatch[A](n: Int, list: List[A]): Option[A] = {
  (n, list) match {
    case (0, h :: _)          => Some(h)
    case (k, _ :: t) if (k > 0) => nthMatch(k - 1, t)
    case _                    => None
  }
}

// 4. Kolekcje
def nthColl[A](n: Int, list: List[A]): Option[A] = {
  list.zipWithIndex.collectFirst { case (x, i) if i == n => x } // lub po prostu: list.lift(n)
}

@main def p03(): Unit = {
  val list = List(1, 1, 2, 3, 5, 8)
  println(s"Lista: $list")
  List(2, 10).map(n =>
    println(s"n = $n")
    println(s"  rekurencja:         ${nthRec(n, list)}")
    println(s"  rekurencja ogonowa: ${nthTailRec(n, list)}")
    println(s"  dopasowanie wzorca: ${nthMatch(n, list)}")
    println(s"  kolekcje:           ${nthColl(n, list)}")
  )
}
