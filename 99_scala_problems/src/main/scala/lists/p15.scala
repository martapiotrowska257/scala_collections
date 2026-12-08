// Duplicate the elements of a list a given number of times.
// Example:
// scala> duplicateN(3, List('a, 'b, 'c, 'c, 'd))
// res0: List[Symbol] = List('a, 'a, 'a, 'b, 'b, 'b, 'c, 'c, 'c, 'c, 'c, 'c, 'd, 'd, 'd)
//
// Uwaga: symbole ('a) są w Scali 3 przestarzałe - zamiast nich używamy znaków ('a').

import scala.annotation.tailrec

// 1. Rekurencja
def duplicateNRec[A](n: Int, list: List[A]): List[A] = {
  // k kopii x doklejonych na początek listy rest
  def repeat(k: Int, x: A, rest: List[A]): List[A] = {
    if (k <= 0) rest
    else x :: repeat(k - 1, x, rest)
  }
  if (list.isEmpty) Nil
  else repeat(n, list.head, duplicateNRec(n, list.tail))
}

// 2. Rekurencja ogonowa
def duplicateNTailRec[A](n: Int, list: List[A]): List[A] = {
  @tailrec
  def helper(k: Int, curr: List[A], acc: List[A]): List[A] = {
    (k, curr) match {
      case (_, Nil)                => acc.reverse
      case (k, _ :: t) if (k <= 0) => helper(n, t, acc)
      case (k, h :: _)             => helper(k - 1, curr, h :: acc)
    }
  }
  helper(n, list, Nil)
}

// 3. Dopasowanie wzorca
def duplicateNMatch[A](n: Int, list: List[A]): List[A] = {
  // k kopii x doklejonych na początek listy rest
  def repeat(k: Int, x: A, rest: List[A]): List[A] = {
    k match {
      case k if (k <= 0) => rest
      case k             => x :: repeat(k - 1, x, rest)
    }
  }
  list match {
    case Nil    => Nil
    case h :: t => repeat(n, h, duplicateNMatch(n, t))
  }
}

// 4. Kolekcje
def duplicateNColl[A](n: Int, list: List[A]): List[A] = {
  list.flatMap(x => List.fill(n)(x))
}

@main def p15(): Unit = {
  val list = List('a', 'b', 'c', 'c', 'd')
  println(s"Lista: $list, n = 3")
  println(s"rekurencja:         ${duplicateNRec(3, list)}")
  println(s"rekurencja ogonowa: ${duplicateNTailRec(3, list)}")
  println(s"dopasowanie wzorca: ${duplicateNMatch(3, list)}")
  println(s"kolekcje:           ${duplicateNColl(3, list)}")
}
