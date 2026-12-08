// Drop every Nth element from a list.
// Example
// scala> drop(3, List('a, 'b, 'c, 'd, 'e, 'f, 'g, 'h, 'i, 'j, 'k))
// res0: List[Symbol] = List('a, 'b, 'd, 'e, 'g, 'h, 'j, 'k)
//
// Uwaga: symbole ('a) są w Scali 3 przestarzałe - zamiast nich używamy znaków ('a').

import scala.annotation.tailrec

// 1. Rekurencja
def dropRec[A](n: Int, list: List[A]): List[A] = {
  def helper(k: Int, curr: List[A]): List[A] = {
    if (curr.isEmpty) Nil
    else if (k == n) helper(1, curr.tail)
    else curr.head :: helper(k + 1, curr.tail)
  }
  helper(1, list)
}

// 2. Rekurencja ogonowa
def dropTailRec[A](n: Int, list: List[A]): List[A] = {
  @tailrec
  def helper(k: Int, curr: List[A], acc: List[A]): List[A] = {
    (k, curr) match {
      case (_, Nil)                => acc.reverse
      case (k, _ :: t) if (k == n) => helper(1, t, acc)
      case (k, h :: t)             => helper(k + 1, t, h :: acc)
    }
  }
  helper(1, list, Nil)
}

// 3. Dopasowanie wzorca
def dropMatch[A](n: Int, list: List[A]): List[A] = {
  def helper(k: Int, curr: List[A]): List[A] = {
    (k, curr) match {
      case (_, Nil)                => Nil
      case (k, _ :: t) if (k == n) => helper(1, t)
      case (k, h :: t)             => h :: helper(k + 1, t)
    }
  }
  helper(1, list)
}

// 4. Kolekcje
def dropColl[A](n: Int, list: List[A]): List[A] = {
  list.zipWithIndex
    .filter((_, idx) => n <= 0 || (idx + 1) % n != 0)
    .map((el, _) => el)
}

@main def p16(): Unit = {
  val list = List('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j', 'k')
  println(s"Lista: $list, n = 3")
  println(s"rekurencja:         ${dropRec(3, list)}")
  println(s"rekurencja ogonowa: ${dropTailRec(3, list)}")
  println(s"dopasowanie wzorca: ${dropMatch(3, list)}")
  println(s"kolekcje:           ${dropColl(3, list)}")
}
