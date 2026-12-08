// Pack consecutive duplicates of list elements into sublists.
// If a list contains repeated elements they should be placed in separate sublists.
// Example:
// scala> pack(List('a, 'a, 'a, 'a, 'b, 'c, 'c, 'a, 'a, 'd, 'e, 'e, 'e, 'e))
// res0: List[List[Symbol]] = List(List('a, 'a, 'a, 'a), List('b), List('c, 'c), List('a, 'a), List('d), List('e, 'e, 'e, 'e))
//
// Uwaga: symbole ('a) są w Scali 3 przestarzałe - zamiast nich używamy znaków ('a').

import scala.annotation.tailrec

// 1. Rekurencja
def packRec[A](list: List[A]): List[List[A]] = {
  if (list.isEmpty) Nil
  else {
    val (run, rest) = list.span(_ == list.head)
    run :: packRec(rest)
  }
}

// 2. Rekurencja ogonowa
def packTailRec[A](list: List[A]): List[List[A]] = {
  @tailrec
  def helper(curr: List[A], group: List[A], acc: List[List[A]]): List[List[A]] = {
    (curr, group) match {
      case (Nil, Nil)                        => acc.reverse
      case (Nil, g)                          => (g :: acc).reverse
      case (h :: t, x :: xs) if (h == x)     => helper(t, h :: x :: xs, acc)
      case (h :: t, Nil)                     => helper(t, h :: Nil, acc)
      case (h :: t, g)                       => helper(t, h :: Nil, g :: acc)
    }
  }
  helper(list, Nil, Nil)
}

// 3. Dopasowanie wzorca
def packMatch[A](list: List[A]): List[List[A]] = {
  list match {
    case Nil => Nil
    case h :: t =>
      packMatch(t) match {
        case (x :: xs) :: rest if (x == h) => (h :: x :: xs) :: rest
        case rest                          => (h :: Nil) :: rest
      }
  }
}

// 4. Kolekcje
def packColl[A](list: List[A]): List[List[A]] = {
  list.foldRight(List.empty[List[A]])((x, acc) =>
    acc match {
      case (y :: ys) :: rest if (y == x) => (x :: y :: ys) :: rest
      case _                             => List(x) :: acc
    }
  )
}

@main def p09(): Unit = {
  val list = List('a', 'a', 'a', 'a', 'b', 'c', 'c', 'a', 'a', 'd', 'e', 'e', 'e', 'e')
  println(s"Lista: $list")
  println(s"rekurencja:         ${packRec(list)}")
  println(s"rekurencja ogonowa: ${packTailRec(list)}")
  println(s"dopasowanie wzorca: ${packMatch(list)}")
  println(s"kolekcje:           ${packColl(list)}")
}
