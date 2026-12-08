// Generate the combinations of K distinct objects chosen from the N elements of a list.
// In how many ways can a committee of 3 be chosen from a group of 12 people?  We all know that there are C(12,3) = 220
// C(12,3)=220 possibilities (C(N,K) denotes the well-known binomial coefficient).  For pure mathematicians, this result may be great.  But we want to really generate all the possibilities.
// Example:
// scala> combinations(3, List('a, 'b, 'c, 'd, 'e, 'f))
// res0: List[List[Symbol]] = List(List('a, 'b, 'c), List('a, 'b, 'd), List('a, 'b, 'e), ... 
//
// Uwaga: symbole ('a) są w Scali 3 przestarzałe - zamiast nich używamy znaków ('a').

import scala.annotation.tailrec

// 1. Rekurencja
def combinationsRec[A](k: Int, list: List[A]): List[List[A]] = {
  // dokłada h na początek każdej kombinacji z combs, wynik dokleja na początek listy rest
  def prefixAll(h: A, combs: List[List[A]], rest: List[List[A]]): List[List[A]] = {
    if (combs.isEmpty) rest
    else (h :: combs.head) :: prefixAll(h, combs.tail, rest)
  }
  if (k == 0) List(Nil)
  else if (list.isEmpty) Nil
  else prefixAll(list.head, combinationsRec(k - 1, list.tail), combinationsRec(k, list.tail))
}

// 2. Rekurencja ogonowa
// Przeszukiwanie w głąb z jawnym stosem stanów: (wybrane elementy (odwrócone), pozostałe elementy, ile jeszcze wybrać).
def combinationsTailRec[A](k: Int, list: List[A]): List[List[A]] = {
  @tailrec
  def helper(stack: List[(List[A], List[A], Int)], acc: List[List[A]]): List[List[A]] = {
    stack match {
      case Nil                                         => acc.reverse
      case (chosen, _, 0) :: t                         => helper(t, chosen.reverse :: acc)
      case (_, rest, k) :: t if (rest.length < k)      => helper(t, acc)
      case (chosen, h :: rest, k) :: t                 =>
        helper((h :: chosen, rest, k - 1) :: (chosen, rest, k) :: t, acc)
      case _ :: t                                      => helper(t, acc)
    }
  }
  helper((Nil, list, k) :: Nil, Nil)
}

// 3. Dopasowanie wzorca
def combinationsMatch[A](k: Int, list: List[A]): List[List[A]] = {
  // dokłada h na początek każdej kombinacji z combs, wynik dokleja na początek listy rest
  def prefixAll(h: A, combs: List[List[A]], rest: List[List[A]]): List[List[A]] = {
    combs match {
      case Nil    => rest
      case c :: t => (h :: c) :: prefixAll(h, t, rest)
    }
  }
  (k, list) match {
    case (0, _)      => List(Nil)
    case (_, Nil)    => Nil
    case (k, h :: t) => prefixAll(h, combinationsMatch(k - 1, t), combinationsMatch(k, t))
  }
}

// 4. Kolekcje
def combinationsColl[A](k: Int, list: List[A]): List[List[A]] = {
  list.combinations(k).toList
}

@main def p26(): Unit = {
  val list = List('a', 'b', 'c', 'd', 'e', 'f')
  println(s"Lista: $list, k = 3")
  println(s"rekurencja:         ${combinationsRec(3, list)}")
  println(s"rekurencja ogonowa: ${combinationsTailRec(3, list)}")
  println(s"dopasowanie wzorca: ${combinationsMatch(3, list)}")
  println(s"kolekcje:           ${combinationsColl(3, list)}")
  println(s"C(12, 3) = ${combinationsTailRec(3, (1 to 12).toList).length}")
}
