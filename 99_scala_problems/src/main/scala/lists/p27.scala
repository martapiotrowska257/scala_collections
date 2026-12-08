// Group the elements of a set into disjoint subsets.
// a) In how many ways can a group of 9 people work in 3 disjoint subgroups of 2, 3 and 4 persons?  Write a function that generates all the possibilities.
// Example:
// scala> group3(List("Aldo", "Beat", "Carla", "David", "Evi", "Flip", "Gary", "Hugo", "Ida"))
// res0: List[List[List[String]]] = List(List(List(Aldo, Beat), List(Carla, David, Evi), List(Flip, Gary, Hugo, Ida)), ... 
// b) Generalize the above predicate in a way that we can specify a list of group sizes and the predicate will return a list of groups.
// Example:
// scala> group(List(2, 2, 5), List("Aldo", "Beat", "Carla", "David", "Evi", "Flip", "Gary", "Hugo", "Ida"))
// res0: List[List[List[String]]] = List(List(List(Aldo, Beat), List(Carla, David), List(Evi, Flip, Gary, Hugo, Ida)), ... 
// Note that we do not want permutations of the group members; i.e. ((Aldo, Beat), …) is the same solution as ((Beat, Aldo), …).  However, we make a difference between ((Aldo, Beat), (Carla, David), …) and ((Carla, David), (Aldo, Beat), …).
// You may find more about this combinatorial problem in a good book on discrete mathematics under the term “multinomial coefficients”.
//
// Każdy wariant korzysta z odpowiadającego mu wariantu funkcji combinations z P26.

import scala.annotation.tailrec

// 1. Rekurencja
def groupRec[A](sizes: List[Int], list: List[A]): List[List[List[A]]] = {
  if (sizes.isEmpty) List(Nil)
  else
    combinationsRec(sizes.head, list).flatMap(c =>
      groupRec(sizes.tail, list.filterNot(c.contains)).map(c :: _)
    )
}

def group3Rec[A](list: List[A]): List[List[List[A]]] = groupRec(List(2, 3, 4), list)

// 2. Rekurencja ogonowa
// Przeszukiwanie w głąb z jawnym stosem stanów: (utworzone grupy (odwrócone), pozostałe osoby, pozostałe rozmiary).
def groupTailRec[A](sizes: List[Int], list: List[A]): List[List[List[A]]] = {
  type State = (List[List[A]], List[A], List[Int])

  @tailrec
  def contains(x: A, l: List[A]): Boolean = {
    l match {
      case Nil                => false
      case h :: _ if (h == x) => true
      case _ :: t             => contains(x, t)
    }
  }
  @tailrec
  def without(l: List[A], excluded: List[A], acc: List[A]): List[A] = {
    l match {
      case Nil                            => acc.reverse
      case h :: t if (contains(h, excluded)) => without(t, excluded, acc)
      case h :: t                         => without(t, excluded, h :: acc)
    }
  }
  // kładzie na stos stan dla każdej kombinacji (combs są odwrócone, więc pierwsza kombinacja trafia na wierzch)
  @tailrec
  def push(combs: List[List[A]], groups: List[List[A]], rest: List[A], sizes: List[Int], stack: List[State]): List[State] = {
    combs match {
      case Nil => stack
      case c :: cs => push(cs, groups, rest, sizes, (c :: groups, without(rest, c, Nil), sizes) :: stack)
    }
  }
  @tailrec
  def helper(stack: List[State], acc: List[List[List[A]]]): List[List[List[A]]] = {
    stack match {
      case Nil                          => acc.reverse
      case (groups, _, Nil) :: t        => helper(t, groups.reverse :: acc)
      case (groups, rest, s :: ss) :: t =>
        helper(push(combinationsTailRec(s, rest).reverse, groups, rest, ss, t), acc)
    }
  }
  helper((Nil, list, sizes) :: Nil, Nil)
}

def group3TailRec[A](list: List[A]): List[List[List[A]]] = groupTailRec(2 :: 3 :: 4 :: Nil, list)

// 3. Dopasowanie wzorca
def groupMatch[A](sizes: List[Int], list: List[A]): List[List[List[A]]] = {
  sizes match {
    case Nil => List(Nil)
    case s :: ss =>
      combinationsMatch(s, list).flatMap(c => groupMatch(ss, list.filterNot(c.contains)).map(c :: _))
  }
}

def group3Match[A](list: List[A]): List[List[List[A]]] = groupMatch(List(2, 3, 4), list)

// 4. Kolekcje
def groupColl[A](sizes: List[Int], list: List[A]): List[List[List[A]]] = {
  sizes
    .foldLeft(List((List.empty[List[A]], list)))((states, s) =>
      states.flatMap((groups, rest) => rest.combinations(s).map(c => (c :: groups, rest.diff(c))))
    )
    .map((groups, _) => groups.reverse)
}

def group3Coll[A](list: List[A]): List[List[List[A]]] = groupColl(List(2, 3, 4), list)

@main def p27(): Unit = {
  val people = List("Aldo", "Beat", "Carla", "David", "Evi", "Flip", "Gary", "Hugo", "Ida")
  def show(res: List[List[List[String]]]): String = s"${res.length} możliwości, np. ${res.take(2)}"
  println(s"Osoby: $people")
  println("a) group3 (2, 3, 4)")
  println(s"  rekurencja:         ${show(group3Rec(people))}")
  println(s"  rekurencja ogonowa: ${show(group3TailRec(people))}")
  println(s"  dopasowanie wzorca: ${show(group3Match(people))}")
  println(s"  kolekcje:           ${show(group3Coll(people))}")
  println("b) group(List(2, 2, 5), ...)")
  println(s"  rekurencja:         ${show(groupRec(List(2, 2, 5), people))}")
  println(s"  rekurencja ogonowa: ${show(groupTailRec(List(2, 2, 5), people))}")
  println(s"  dopasowanie wzorca: ${show(groupMatch(List(2, 2, 5), people))}")
  println(s"  kolekcje:           ${show(groupColl(List(2, 2, 5), people))}")
}
