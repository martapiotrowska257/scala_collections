// Run-length encoding of a list (direct solution).
// Implement the so-called run-length encoding data compression method directly.  I.e. don’t use other methods you’ve written (like P09’s pack); do all the work directly.
// Example:
// scala> encodeDirect(List('a, 'a, 'a, 'a, 'b, 'c, 'c, 'a, 'a, 'd, 'e, 'e, 'e, 'e))
// res0: List[(Int, Symbol)] = List((4,'a), (1,'b), (2,'c), (2,'a), (1,'d), (4,'e))
//
// Uwaga: symbole ('a) są w Scali 3 przestarzałe - zamiast nich używamy znaków ('a').

import scala.annotation.tailrec

// 1. Rekurencja
def encodeDirectRec[A](list: List[A]): List[(Int, A)] = {
  if (list.isEmpty) Nil
  else {
    val (run, rest) = list.span(_ == list.head)
    (run.length, list.head) :: encodeDirectRec(rest)
  }
}

// 2. Rekurencja ogonowa
def encodeDirectTailRec[A](list: List[A]): List[(Int, A)] = {
  @tailrec
  def helper(curr: List[A], acc: List[(Int, A)]): List[(Int, A)] = {
    (curr, acc) match {
      case (Nil, _)                            => acc.reverse
      case (h :: t, (n, e) :: rest) if (h == e) => helper(t, (n + 1, e) :: rest)
      case (h :: t, _)                         => helper(t, (1, h) :: acc)
    }
  }
  helper(list, Nil)
}

// 3. Dopasowanie wzorca
def encodeDirectMatch[A](list: List[A]): List[(Int, A)] = {
  list match {
    case Nil => Nil
    case h :: t =>
      encodeDirectMatch(t) match {
        case (n, e) :: rest if (e == h) => (n + 1, e) :: rest
        case rest                       => (1, h) :: rest
      }
  }
}

// 4. Kolekcje
def encodeDirectColl[A](list: List[A]): List[(Int, A)] = {
  list.foldRight(List.empty[(Int, A)])((x, acc) =>
    acc match {
      case (n, e) :: rest if (e == x) => (n + 1, e) :: rest
      case _                          => (1, x) :: acc
    }
  )
}

@main def p13(): Unit = {
  val list = List('a', 'a', 'a', 'a', 'b', 'c', 'c', 'a', 'a', 'd', 'e', 'e', 'e', 'e')
  println(s"Lista: $list")
  println(s"rekurencja:         ${encodeDirectRec(list)}")
  println(s"rekurencja ogonowa: ${encodeDirectTailRec(list)}")
  println(s"dopasowanie wzorca: ${encodeDirectMatch(list)}")
  println(s"kolekcje:           ${encodeDirectColl(list)}")
}
