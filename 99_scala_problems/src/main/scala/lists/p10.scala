// Use the result of problem P09 to implement the so-called run-length encoding data compression method.
// Consecutive duplicates of elements are encoded as tuples (N, E) where N is the number of duplicates of the element E.
// Example:
// scala> encode(List('a, 'a, 'a, 'a, 'b, 'c, 'c, 'a, 'a, 'd, 'e, 'e, 'e, 'e))
// res0: List[(Int, Symbol)] = List((4,'a), (1,'b), (2,'c), (2,'a), (1,'d), (4,'e))
//
// Uwaga: symbole ('a) są w Scali 3 przestarzałe - zamiast nich używamy znaków ('a').
// Każdy wariant korzysta z odpowiadającego mu wariantu funkcji pack z P09.

import scala.annotation.tailrec

// 1. Rekurencja
def encodeRec[A](list: List[A]): List[(Int, A)] = {
  def helper(packs: List[List[A]]): List[(Int, A)] = {
    if (packs.isEmpty) Nil
    else (packs.head.length, packs.head.head) :: helper(packs.tail)
  }
  helper(packRec(list))
}

// 2. Rekurencja ogonowa
def encodeTailRec[A](list: List[A]): List[(Int, A)] = {
  @tailrec
  def helper(packs: List[List[A]], acc: List[(Int, A)]): List[(Int, A)] = {
    packs match {
      case Nil                  => acc.reverse
      case (g @ (h :: _)) :: t  => helper(t, (g.length, h) :: acc)
      case Nil :: t             => helper(t, acc)
    }
  }
  helper(packTailRec(list), Nil)
}

// 3. Dopasowanie wzorca
def encodeMatch[A](list: List[A]): List[(Int, A)] = {
  def helper(packs: List[List[A]]): List[(Int, A)] = {
    packs match {
      case (g @ (h :: _)) :: t => (g.length, h) :: helper(t)
      case Nil :: t            => helper(t)
      case Nil                 => Nil
    }
  }
  helper(packMatch(list))
}

// 4. Kolekcje
def encodeColl[A](list: List[A]): List[(Int, A)] = {
  packColl(list).map(g => (g.length, g.head))
}

@main def p10(): Unit = {
  val list = List('a', 'a', 'a', 'a', 'b', 'c', 'c', 'a', 'a', 'd', 'e', 'e', 'e', 'e')
  println(s"Lista: $list")
  println(s"rekurencja:         ${encodeRec(list)}")
  println(s"rekurencja ogonowa: ${encodeTailRec(list)}")
  println(s"dopasowanie wzorca: ${encodeMatch(list)}")
  println(s"kolekcje:           ${encodeColl(list)}")
}
