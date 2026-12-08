// Eliminate consecutive duplicates of list elements.
// If a list contains repeated elements they should be replaced with a single copy of the element. The order of the elements should not be changed.
// Example:
// scala> compress(List('a, 'a, 'a, 'a, 'b, 'c, 'c, 'a, 'a, 'd, 'e, 'e, 'e, 'e))
// res0: List[Symbol] = List('a, 'b, 'c, 'a, 'd, 'e)
//
// Uwaga: symbole ('a) są w Scali 3 przestarzałe - zamiast nich używamy znaków ('a').

import scala.annotation.tailrec

// 1. Rekurencja
def compressRec[A](list: List[A]): List[A] = {
  if (list.isEmpty) Nil
  else list.head :: compressRec(list.tail.dropWhile(_ == list.head))
}

// 2. Rekurencja ogonowa
def compressTailRec[A](list: List[A]): List[A] = {
  @tailrec
  def helper(curr: List[A], acc: List[A]): List[A] = {
    (curr, acc) match {
      case (Nil, _)                      => acc.reverse
      case (h :: t, a :: _) if (h == a) => helper(t, acc)
      case (h :: t, _)                   => helper(t, h :: acc)
    }
  }
  helper(list, Nil)
}

// 3. Dopasowanie wzorca
def compressMatch[A](list: List[A]): List[A] = {
  list match {
    case h :: (t @ (n :: _)) if (h == n) => compressMatch(t)
    case h :: t                          => h :: compressMatch(t)
    case Nil                             => Nil
  }
}

// 4. Kolekcje
def compressColl[A](list: List[A]): List[A] = {
  list.foldRight(List.empty[A])((x, acc) =>
    acc match {
      case h :: _ if (h == x) => acc
      case _                  => x :: acc
    }
  )
}

@main def p08(): Unit = {
  val list = List('a', 'a', 'a', 'a', 'b', 'c', 'c', 'a', 'a', 'd', 'e', 'e', 'e', 'e')
  println(s"Lista: $list")
  println(s"rekurencja:         ${compressRec(list)}")
  println(s"rekurencja ogonowa: ${compressTailRec(list)}")
  println(s"dopasowanie wzorca: ${compressMatch(list)}")
  println(s"kolekcje:           ${compressColl(list)}")
}
