// Sorting a list of lists according to length of sublists.
// a) We suppose that a list contains elements that are lists themselves.  The objective is to sort the elements of the list according to their length.  E.g. short lists first, longer lists later, or vice versa.
// Example:
// scala> lsort(List(List('a, 'b, 'c), List('d, 'e), List('f, 'g, 'h), List('d, 'e), List('i, 'j, 'k, 'l), List('m, 'n), List('o)))
// res0: List[List[Symbol]] = List(List('o), List('d, 'e), List('d, 'e), List('m, 'n), List('a, 'b, 'c), List('f, 'g, 'h), List('i, 'j, 'k, 'l))
// b) Again, we suppose that a list contains elements that are lists themselves.  But this time the objective is to sort the elements according to their length frequency; i.e. in the default, sorting is done ascendingly, lists with rare lengths are placed, others with a more frequent length come later.
// Example:
// scala> lsortFreq(List(List('a, 'b, 'c), List('d, 'e), List('f, 'g, 'h), List('d, 'e), List('i, 'j, 'k, 'l), List('m, 'n), List('o)))
// res1: List[List[Symbol]] = List(List('i, 'j, 'k, 'l), List('o), List('a, 'b, 'c), List('f, 'g, 'h), List('d, 'e), List('d, 'e), List('m, 'n))
// Note that in the above example, the first two lists in the result have length 4 and 1 and both lengths appear just once.  The third and fourth lists have length 3 and there are two list of this length.  Finally, the last three lists have length 2.  This is the most frequent length.
//
// Uwaga: symbole ('a) są w Scali 3 przestarzałe - zamiast nich używamy znaków ('a').
// Wszystkie sortowania są stabilne (elementy o równym kluczu zachowują kolejność).

import scala.annotation.tailrec

// 1. Rekurencja (sortowanie przez wstawianie)
def sortByKeyRec[A](list: List[A], key: A => Int): List[A] = {
  def insert(x: A, sorted: List[A]): List[A] = {
    if (sorted.isEmpty || key(x) <= key(sorted.head)) x :: sorted
    else sorted.head :: insert(x, sorted.tail)
  }
  if (list.isEmpty) Nil
  else insert(list.head, sortByKeyRec(list.tail, key))
}

def lsortRec[A](list: List[List[A]]): List[List[A]] = sortByKeyRec(list, _.length)

def lsortFreqRec[A](list: List[List[A]]): List[List[A]] = {
  def count(len: Int, l: List[List[A]]): Int = {
    if (l.isEmpty) 0
    else (if (l.head.length == len) 1 else 0) + count(len, l.tail)
  }
  sortByKeyRec(list, x => count(x.length, list))
}

// 2. Rekurencja ogonowa (sortowanie przez wstawianie par (klucz, element))
def sortByKeyTailRec[A](pairs: List[(Int, A)]): List[A] = {
  @tailrec
  def prependAll(revFront: List[(Int, A)], acc: List[(Int, A)]): List[(Int, A)] = {
    revFront match {
      case Nil    => acc
      case h :: t => prependAll(t, h :: acc)
    }
  }
  // wstawia x za wszystkimi elementami o kluczu <= klucz x (stabilność)
  @tailrec
  def insert(x: (Int, A), sorted: List[(Int, A)], revFront: List[(Int, A)]): List[(Int, A)] = {
    (x, sorted) match {
      case ((k, _), (hk, hv) :: t) if (hk <= k) => insert(x, t, (hk, hv) :: revFront)
      case _                                    => prependAll(revFront, x :: sorted)
    }
  }
  @tailrec
  def sort(curr: List[(Int, A)], sorted: List[(Int, A)]): List[(Int, A)] = {
    curr match {
      case Nil    => sorted
      case h :: t => sort(t, insert(h, sorted, Nil))
    }
  }
  @tailrec
  def values(curr: List[(Int, A)], acc: List[A]): List[A] = {
    curr match {
      case Nil         => acc.reverse
      case (_, v) :: t => values(t, v :: acc)
    }
  }
  values(sort(pairs, Nil), Nil)
}

def lsortTailRec[A](list: List[List[A]]): List[List[A]] = {
  @tailrec
  def withKeys(curr: List[List[A]], acc: List[(Int, List[A])]): List[(Int, List[A])] = {
    curr match {
      case Nil    => acc.reverse
      case h :: t => withKeys(t, (h.length, h) :: acc)
    }
  }
  sortByKeyTailRec(withKeys(list, Nil))
}

def lsortFreqTailRec[A](list: List[List[A]]): List[List[A]] = {
  @tailrec
  def count(len: Int, curr: List[List[A]], acc: Int): Int = {
    curr match {
      case Nil                          => acc
      case h :: t if (h.length == len) => count(len, t, acc + 1)
      case _ :: t                       => count(len, t, acc)
    }
  }
  @tailrec
  def withKeys(curr: List[List[A]], acc: List[(Int, List[A])]): List[(Int, List[A])] = {
    curr match {
      case Nil    => acc.reverse
      case h :: t => withKeys(t, (count(h.length, list, 0), h) :: acc)
    }
  }
  sortByKeyTailRec(withKeys(list, Nil))
}

// 3. Dopasowanie wzorca
def sortByKeyMatch[A](list: List[A], key: A => Int): List[A] = {
  def insert(x: A, sorted: List[A]): List[A] = {
    sorted match {
      case h :: t if (key(h) < key(x)) => h :: insert(x, t)
      case _                           => x :: sorted
    }
  }
  list match {
    case Nil    => Nil
    case h :: t => insert(h, sortByKeyMatch(t, key))
  }
}

def lsortMatch[A](list: List[List[A]]): List[List[A]] = sortByKeyMatch(list, _.length)

def lsortFreqMatch[A](list: List[List[A]]): List[List[A]] = {
  def count(len: Int, l: List[List[A]]): Int = {
    l match {
      case Nil                          => 0
      case h :: t if (h.length == len) => 1 + count(len, t)
      case _ :: t                       => count(len, t)
    }
  }
  sortByKeyMatch(list, x => count(x.length, list))
}

// 4. Kolekcje
def lsortColl[A](list: List[List[A]]): List[List[A]] = list.sortBy(_.length)

def lsortFreqColl[A](list: List[List[A]]): List[List[A]] = {
  val freq = list.groupMapReduce(_.length)(_ => 1)(_ + _)
  list.sortBy(l => freq(l.length))
}

@main def p28(): Unit = {
  val list = List(
    List('a', 'b', 'c'),
    List('d', 'e'),
    List('f', 'g', 'h'),
    List('d', 'e'),
    List('i', 'j', 'k', 'l'),
    List('m', 'n'),
    List('o')
  )
  println(s"Lista: $list")
  println("a) lsort")
  println(s"  rekurencja:         ${lsortRec(list)}")
  println(s"  rekurencja ogonowa: ${lsortTailRec(list)}")
  println(s"  dopasowanie wzorca: ${lsortMatch(list)}")
  println(s"  kolekcje:           ${lsortColl(list)}")
  println("b) lsortFreq")
  println(s"  rekurencja:         ${lsortFreqRec(list)}")
  println(s"  rekurencja ogonowa: ${lsortFreqTailRec(list)}")
  println(s"  dopasowanie wzorca: ${lsortFreqMatch(list)}")
  println(s"  kolekcje:           ${lsortFreqColl(list)}")
}
