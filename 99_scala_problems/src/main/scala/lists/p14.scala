// Duplicate the elements of a list.
// Example:
// scala> duplicate(List('a, 'b, 'c, 'c, 'd))
// res0: List[Symbol] = List('a, 'a, 'b, 'b, 'c, 'c, 'c, 'c, 'd, 'd)
//
// Uwaga: symbole ('a) są w Scali 3 przestarzałe - zamiast nich używamy znaków ('a').

import scala.annotation.tailrec

// 1. Rekurencja
def duplicateRec[A](list: List[A]): List[A] = {
  if (list.isEmpty) Nil
  else list.head :: list.head :: duplicateRec(list.tail)
}

// 2. Rekurencja ogonowa
def duplicateTailRec[A](list: List[A]): List[A] = {
  @tailrec
  def helper(curr: List[A], acc: List[A]): List[A] = {
    curr match {
      case Nil    => acc.reverse
      case h :: t => helper(t, h :: h :: acc)
    }
  }
  helper(list, Nil)
}

// 3. Dopasowanie wzorca
def duplicateMatch[A](list: List[A]): List[A] = {
  list match {
    case Nil    => Nil
    case h :: t => h :: h :: duplicateMatch(t)
  }
}

// 4. Kolekcje
def duplicateColl[A](list: List[A]): List[A] = {
  list.flatMap(x => List(x, x))
}

@main def p14(): Unit = {
  val list = List('a', 'b', 'c', 'c', 'd')
  println(s"Lista: $list")
  println(s"rekurencja:         ${duplicateRec(list)}")
  println(s"rekurencja ogonowa: ${duplicateTailRec(list)}")
  println(s"dopasowanie wzorca: ${duplicateMatch(list)}")
  println(s"kolekcje:           ${duplicateColl(list)}")
}
