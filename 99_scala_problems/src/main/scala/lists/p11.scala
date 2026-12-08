// Modified run-length encoding.
// Modify the result of problem P10 in such a way that if an element has no duplicates it is simply copied into the result list.  Only elements with duplicates are transferred as (N, E) terms.
// Example:
// scala> encodeModified(List('a, 'a, 'a, 'a, 'b, 'c, 'c, 'a, 'a, 'd, 'e, 'e, 'e, 'e))
// res0: List[Any] = List((4,'a), 'b, (2,'c), (2,'a), 'd, (4,'e))
//
// Uwaga: symbole ('a) są w Scali 3 przestarzałe - zamiast nich używamy znaków ('a').
// Każdy wariant korzysta z odpowiadającego mu wariantu funkcji encode z P10.

import scala.annotation.tailrec

// 1. Rekurencja
def encodeModifiedRec[A](list: List[A]): List[Any] = {
  def helper(enc: List[(Int, A)]): List[Any] = {
    if (enc.isEmpty) Nil
    else if (enc.head._1 == 1) enc.head._2 :: helper(enc.tail)
    else enc.head :: helper(enc.tail)
  }
  helper(encodeRec(list))
}

// 2. Rekurencja ogonowa
def encodeModifiedTailRec[A](list: List[A]): List[Any] = {
  @tailrec
  def helper(enc: List[(Int, A)], acc: List[Any]): List[Any] = {
    enc match {
      case Nil           => acc.reverse
      case (1, e) :: t   => helper(t, e :: acc)
      case pair :: t     => helper(t, pair :: acc)
    }
  }
  helper(encodeTailRec(list), Nil)
}

// 3. Dopasowanie wzorca
def encodeModifiedMatch[A](list: List[A]): List[Any] = {
  def helper(enc: List[(Int, A)]): List[Any] = {
    enc match {
      case Nil         => Nil
      case (1, e) :: t => e :: helper(t)
      case pair :: t   => pair :: helper(t)
    }
  }
  helper(encodeMatch(list))
}

// 4. Kolekcje
def encodeModifiedColl[A](list: List[A]): List[Any] = {
  encodeColl(list).map[Any] {
    case (1, e) => e
    case pair   => pair
  }
}

@main def p11(): Unit = {
  val list = List('a', 'a', 'a', 'a', 'b', 'c', 'c', 'a', 'a', 'd', 'e', 'e', 'e', 'e')
  println(s"Lista: $list")
  println(s"rekurencja:         ${encodeModifiedRec(list)}")
  println(s"rekurencja ogonowa: ${encodeModifiedTailRec(list)}")
  println(s"dopasowanie wzorca: ${encodeModifiedMatch(list)}")
  println(s"kolekcje:           ${encodeModifiedColl(list)}")
}
