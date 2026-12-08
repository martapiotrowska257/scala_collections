// Find the last element of a list.
// Example:
// scala> last(List(1, 1, 2, 3, 5, 8))
// res0: Int = 8

import scala.annotation.tailrec

// Funkcje zwracają Option: Some(element) albo None ("nic") dla pustej listy.

// 1. Rekurencja
def lastRec[A](list: List[A]): Option[A] = {
  if (list.isEmpty) None
  else if (list.tail.isEmpty) Some(list.head)
  else lastRec(list.tail)
}

// 2. Rekurencja ogonowa
def lastTailRec[A](list: List[A]): Option[A] = {
  @tailrec
  def helper(curr: List[A]): Option[A] = {
    curr match {
      case Nil      => None
      case h :: Nil => Some(h)
      case _ :: t   => helper(t)
    }
  }
  helper(list)
}

// 3. Dopasowanie wzorca
def lastMatch[A](list: List[A]): Option[A] = {
  list match {
    case last :: Nil => Some(last)
    case _ :: t      => lastMatch(t)
    case Nil         => None
  }
}

// 4. Kolekcje
def lastColl[A](list: List[A]): Option[A] = {
  list.reduceLeftOption((_, b) => b) // lub po prostu: list.lastOption
}

@main def p01(): Unit = {
  List(List(1, 1, 2, 3, 5, 8), List()).map(list =>
    println(s"Lista: $list")
    println(s"  rekurencja:         ${lastRec(list)}")
    println(s"  rekurencja ogonowa: ${lastTailRec(list)}")
    println(s"  dopasowanie wzorca: ${lastMatch(list)}")
    println(s"  kolekcje:           ${lastColl(list)}")
  )
}
