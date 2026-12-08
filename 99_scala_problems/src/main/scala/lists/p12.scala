// Decode a run-length encoded list.
// Given a run-length code list generated as specified in problem P10, construct its uncompressed version.
// Example:
// scala> decode(List((4, 'a), (1, 'b), (2, 'c), (2, 'a), (1, 'd), (4, 'e)))
// res0: List[Symbol] = List('a, 'a, 'a, 'a, 'b, 'c, 'c, 'a, 'a, 'd, 'e, 'e, 'e, 'e)
//
// Uwaga: symbole ('a) są w Scali 3 przestarzałe - zamiast nich używamy znaków ('a').

import scala.annotation.tailrec

// 1. Rekurencja
def decodeRec[A](list: List[(Int, A)]): List[A] = {
  // n kopii e doklejonych na początek listy rest
  def repeat(n: Int, e: A, rest: List[A]): List[A] = {
    if (n <= 0) rest
    else e :: repeat(n - 1, e, rest)
  }
  if (list.isEmpty) Nil
  else repeat(list.head._1, list.head._2, decodeRec(list.tail))
}

// 2. Rekurencja ogonowa
def decodeTailRec[A](list: List[(Int, A)]): List[A] = {
  @tailrec
  def helper(curr: List[(Int, A)], acc: List[A]): List[A] = {
    curr match {
      case Nil                     => acc.reverse
      case (n, _) :: t if (n <= 0) => helper(t, acc)
      case (n, e) :: t             => helper((n - 1, e) :: t, e :: acc)
    }
  }
  helper(list, Nil)
}

// 3. Dopasowanie wzorca
def decodeMatch[A](list: List[(Int, A)]): List[A] = {
  list match {
    case Nil                     => Nil
    case (n, _) :: t if (n <= 0) => decodeMatch(t)
    case (n, e) :: t             => e :: decodeMatch((n - 1, e) :: t)
  }
}

// 4. Kolekcje
def decodeColl[A](list: List[(Int, A)]): List[A] = {
  list.flatMap((n, e) => List.fill(n)(e))
}

@main def p12(): Unit = {
  val list = List((4, 'a'), (1, 'b'), (2, 'c'), (2, 'a'), (1, 'd'), (4, 'e'))
  println(s"Lista: $list")
  println(s"rekurencja:         ${decodeRec(list)}")
  println(s"rekurencja ogonowa: ${decodeTailRec(list)}")
  println(s"dopasowanie wzorca: ${decodeMatch(list)}")
  println(s"kolekcje:           ${decodeColl(list)}")
}
