// Find the last but one element of a list.
// Example:
// scala> penultimate(List(1, 1, 2, 3, 5, 8))
// res0: Int = 5

import scala.annotation.tailrec

// Funkcje zwracają Option: Some(element) albo None ("nic"), gdy lista ma mniej niż 2 elementy.

// 1. Rekurencja
def penultimateRec[A](list: List[A]): Option[A] = {
  if (list.isEmpty || list.tail.isEmpty) None
  else if (list.tail.tail.isEmpty) Some(list.head)
  else penultimateRec(list.tail)
}

// 2. Rekurencja ogonowa
def penultimateTailRec[A](list: List[A]): Option[A] = {
  @tailrec
  def helper(curr: List[A]): Option[A] = {
    curr match {
      case h :: _ :: Nil => Some(h)
      case _ :: t        => helper(t)
      case Nil           => None
    }
  }
  helper(list)
}

// 3. Dopasowanie wzorca
def penultimateMatch[A](list: List[A]): Option[A] = {
  list match {
    case x :: _ :: Nil => Some(x)
    case _ :: t        => penultimateMatch(t)
    case Nil           => None
  }
}

// 4. Kolekcje
def penultimateColl[A](list: List[A]): Option[A] = {
  list.dropRight(1).lastOption
}

@main def p02(): Unit = {
  List(List(1, 1, 2, 3, 5, 8), List(1)).map(list =>
    println(s"Lista: $list")
    println(s"  rekurencja:         ${penultimateRec(list)}")
    println(s"  rekurencja ogonowa: ${penultimateTailRec(list)}")
    println(s"  dopasowanie wzorca: ${penultimateMatch(list)}")
    println(s"  kolekcje:           ${penultimateColl(list)}")
  )
}
