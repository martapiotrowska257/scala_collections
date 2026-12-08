// Split a list into two parts.
// The length of the first part is given.  Use a Tuple for your result.
// Example:
// scala> split(3, List('a, 'b, 'c, 'd, 'e, 'f, 'g, 'h, 'i, 'j, 'k))
// res0: (List[Symbol], List[Symbol]) = (List('a, 'b, 'c),List('d, 'e, 'f, 'g, 'h, 'i, 'j, 'k))
//
// Uwaga: symbole ('a) są w Scali 3 przestarzałe - zamiast nich używamy znaków ('a').

import scala.annotation.tailrec

// 1. Rekurencja
def splitRec[A](n: Int, list: List[A]): (List[A], List[A]) = {
  if (n <= 0 || list.isEmpty) (Nil, list)
  else {
    val (front, back) = splitRec(n - 1, list.tail)
    (list.head :: front, back)
  }
}

// 2. Rekurencja ogonowa
def splitTailRec[A](n: Int, list: List[A]): (List[A], List[A]) = {
  @tailrec
  def helper(k: Int, curr: List[A], acc: List[A]): (List[A], List[A]) = {
    (k, curr) match {
      case (k, h :: t) if (k > 0) => helper(k - 1, t, h :: acc)
      case _                      => (acc.reverse, curr)
    }
  }
  helper(n, list, Nil)
}

// 3. Dopasowanie wzorca
def splitMatch[A](n: Int, list: List[A]): (List[A], List[A]) = {
  (n, list) match {
    case (k, h :: t) if (k > 0) =>
      splitMatch(k - 1, t) match {
        case (front, back) => (h :: front, back)
      }
    case _ => (Nil, list)
  }
}

// 4. Kolekcje
def splitColl[A](n: Int, list: List[A]): (List[A], List[A]) = {
  (list.take(n), list.drop(n)) // lub: list.splitAt(n)
}

@main def p17(): Unit = {
  val list = List('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j', 'k')
  println(s"Lista: $list, n = 3")
  println(s"rekurencja:         ${splitRec(3, list)}")
  println(s"rekurencja ogonowa: ${splitTailRec(3, list)}")
  println(s"dopasowanie wzorca: ${splitMatch(3, list)}")
  println(s"kolekcje:           ${splitColl(3, list)}")
}
