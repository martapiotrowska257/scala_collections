// Insert an element at a given position into a list.
// Example:
// scala> insertAt('new, 1, List('a, 'b, 'c, 'd))
// res0: List[Symbol] = List('a, 'new, 'b, 'c, 'd)
//
// Uwaga: symbole ('a) są w Scali 3 przestarzałe - zamiast nich używamy napisów ("a").

import scala.annotation.tailrec

// 1. Rekurencja
def insertAtRec[A](e: A, n: Int, list: List[A]): List[A] = {
  if (n <= 0 || list.isEmpty) e :: list
  else list.head :: insertAtRec(e, n - 1, list.tail)
}

// 2. Rekurencja ogonowa
def insertAtTailRec[A](e: A, n: Int, list: List[A]): List[A] = {
  @tailrec
  def prependAll(revFront: List[A], acc: List[A]): List[A] = {
    revFront match {
      case Nil    => acc
      case h :: t => prependAll(t, h :: acc)
    }
  }
  @tailrec
  def helper(k: Int, curr: List[A], revFront: List[A]): List[A] = {
    (k, curr) match {
      case (k, h :: t) if (k > 0) => helper(k - 1, t, h :: revFront)
      case _                      => prependAll(revFront, e :: curr)
    }
  }
  helper(n, list, Nil)
}

// 3. Dopasowanie wzorca
def insertAtMatch[A](e: A, n: Int, list: List[A]): List[A] = {
  (n, list) match {
    case (k, h :: t) if (k > 0) => h :: insertAtMatch(e, k - 1, t)
    case _                      => e :: list
  }
}

// 4. Kolekcje
def insertAtColl[A](e: A, n: Int, list: List[A]): List[A] = {
  list.take(n).foldRight(e :: list.drop(n))(_ :: _) // lub: list.patch(n, List(e), 0)
}

@main def p21(): Unit = {
  val list = List("a", "b", "c", "d")
  println(s"Lista: $list, element = new, n = 1")
  println(s"rekurencja:         ${insertAtRec("new", 1, list)}")
  println(s"rekurencja ogonowa: ${insertAtTailRec("new", 1, list)}")
  println(s"dopasowanie wzorca: ${insertAtMatch("new", 1, list)}")
  println(s"kolekcje:           ${insertAtColl("new", 1, list)}")
}
