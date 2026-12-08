// Extract a slice from a list.
// Given two indices, I and K, the slice is the list containing the elements from and including the Ith element up to but not including the Kth element of the original list.  Start counting the elements with 0.
// Example:
// scala> slice(3, 7, List('a, 'b, 'c, 'd, 'e, 'f, 'g, 'h, 'i, 'j, 'k))
// res0: List[Symbol] = List('d, 'e, 'f, 'g)
//
// Uwaga: symbole ('a) są w Scali 3 przestarzałe - zamiast nich używamy znaków ('a').

import scala.annotation.tailrec

// 1. Rekurencja
def sliceRec[A](i: Int, k: Int, list: List[A]): List[A] = {
  if (list.isEmpty || k <= 0) Nil
  else if (i > 0) sliceRec(i - 1, k - 1, list.tail)
  else list.head :: sliceRec(0, k - 1, list.tail)
}

// 2. Rekurencja ogonowa
def sliceTailRec[A](i: Int, k: Int, list: List[A]): List[A] = {
  @tailrec
  def helper(idx: Int, curr: List[A], acc: List[A]): List[A] = {
    curr match {
      case h :: t if (idx >= i && idx < k) => helper(idx + 1, t, h :: acc)
      case _ :: t if (idx < k)             => helper(idx + 1, t, acc)
      case _                               => acc.reverse
    }
  }
  helper(0, list, Nil)
}

// 3. Dopasowanie wzorca
def sliceMatch[A](i: Int, k: Int, list: List[A]): List[A] = {
  (i, k, list) match {
    case (_, k, _) if (k <= 0)      => Nil
    case (_, _, Nil)                => Nil
    case (i, k, h :: t) if (i <= 0) => h :: sliceMatch(0, k - 1, t)
    case (i, k, _ :: t)             => sliceMatch(i - 1, k - 1, t)
  }
}

// 4. Kolekcje
def sliceColl[A](i: Int, k: Int, list: List[A]): List[A] = {
  list.drop(i).take(k - math.max(i, 0)) // przedział [i, k), lub: list.slice(i, k)
}

@main def p18(): Unit = {
  val list = List('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j', 'k')
  println(s"Lista: $list, i = 3, k = 7")
  println(s"rekurencja:         ${sliceRec(3, 7, list)}")
  println(s"rekurencja ogonowa: ${sliceTailRec(3, 7, list)}")
  println(s"dopasowanie wzorca: ${sliceMatch(3, 7, list)}")
  println(s"kolekcje:           ${sliceColl(3, 7, list)}")
}
