// Remove the Kth element from a list.
// Return the list and the removed element in a Tuple.  Elements are numbered from 0.
// Example:
// scala> removeAt(1, List('a, 'b, 'c, 'd))
// res0: (List[Symbol], Symbol) = (List('a, 'c, 'd),'b)
//
// Uwaga: symbole ('a) są w Scali 3 przestarzałe - zamiast nich używamy znaków ('a').

import scala.annotation.tailrec

// Funkcje zwracają Option: Some((lista bez elementu, element)) albo None ("nic"),
// gdy elementu o tym numerze nie ma.

// 1. Rekurencja
def removeAtRec[A](n: Int, list: List[A]): Option[(List[A], A)] = {
  if (n < 0 || list.isEmpty) None
  else if (n == 0) Some((list.tail, list.head))
  else removeAtRec(n - 1, list.tail).map((rest, removed) => (list.head :: rest, removed))
}

// 2. Rekurencja ogonowa
def removeAtTailRec[A](n: Int, list: List[A]): Option[(List[A], A)] = {
  @tailrec
  def prependAll(revFront: List[A], acc: List[A]): List[A] = {
    revFront match {
      case Nil    => acc
      case h :: t => prependAll(t, h :: acc)
    }
  }
  @tailrec
  def helper(k: Int, curr: List[A], revFront: List[A]): Option[(List[A], A)] = {
    (k, curr) match {
      case (0, h :: t)            => Some((prependAll(revFront, t), h))
      case (k, h :: t) if (k > 0) => helper(k - 1, t, h :: revFront)
      case _                      => None
    }
  }
  helper(n, list, Nil)
}

// 3. Dopasowanie wzorca
def removeAtMatch[A](n: Int, list: List[A]): Option[(List[A], A)] = {
  (n, list) match {
    case (0, h :: t) => Some((t, h))
    case (k, h :: t) if (k > 0) =>
      removeAtMatch(k - 1, t) match {
        case Some((rest, removed)) => Some((h :: rest, removed))
        case None                  => None
      }
    case _ => None
  }
}

// 4. Kolekcje
def removeAtColl[A](n: Int, list: List[A]): Option[(List[A], A)] = {
  val rest = list.zipWithIndex
    .filter((_, idx) => idx != n)
    .map((el, _) => el)
  list.lift(n).map(removed => (rest, removed))
}

@main def p20(): Unit = {
  val list = List('a', 'b', 'c', 'd')
  println(s"Lista: $list")
  List(1, 7).map(n =>
    println(s"n = $n")
    println(s"  rekurencja:         ${removeAtRec(n, list)}")
    println(s"  rekurencja ogonowa: ${removeAtTailRec(n, list)}")
    println(s"  dopasowanie wzorca: ${removeAtMatch(n, list)}")
    println(s"  kolekcje:           ${removeAtColl(n, list)}")
  )
}
