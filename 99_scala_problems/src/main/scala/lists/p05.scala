// Reverse a list.
// Example:
// scala> reverse(List(1, 1, 2, 3, 5, 8))
// res0: List[Int] = List(8, 5, 3, 2, 1, 1)

import scala.annotation.tailrec

// 1. Rekurencja
def reverseRec[A](list: List[A]): List[A] = {
  if (list.isEmpty) Nil
  else reverseRec(list.tail) :+ list.head
}

// 2. Rekurencja ogonowa
def reverseTailRec[A](list: List[A]): List[A] = {
  @tailrec
  def helper(curr: List[A], acc: List[A]): List[A] = {
    curr match {
      case Nil    => acc
      case h :: t => helper(t, h :: acc)
    }
  }
  helper(list, Nil)
}

// 3. Dopasowanie wzorca
def reverseMatch[A](list: List[A]): List[A] = {
  list match {
    case h :: t => reverseMatch(t) :+ h
    case Nil    => Nil
  }
}

// 4. Kolekcje
def reverseColl[A](list: List[A]): List[A] = {
  list.foldLeft(List.empty[A])((acc, x) => x :: acc) // lub po prostu: list.reverse
}

@main def p05(): Unit = {
  val list = List(1, 1, 2, 3, 5, 8)
  println(s"Lista: $list")
  println(s"rekurencja:         ${reverseRec(list)}")
  println(s"rekurencja ogonowa: ${reverseTailRec(list)}")
  println(s"dopasowanie wzorca: ${reverseMatch(list)}")
  println(s"kolekcje:           ${reverseColl(list)}")
}
