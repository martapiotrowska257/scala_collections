// Find the number of elements of a list.
// Example:
// scala> length(List(1, 1, 2, 3, 5, 8))
// res0: Int = 6

import scala.annotation.tailrec

// 1. Rekurencja
def lengthRec[A](list: List[A]): Int = {
  if (list.isEmpty) 0
  else 1 + lengthRec(list.tail)
}

// 2. Rekurencja ogonowa
def lengthTailRec[A](list: List[A]): Int = {
  @tailrec
  def helper(curr: List[A], acc: Int): Int = {
    curr match {
      case Nil    => acc
      case _ :: t => helper(t, acc + 1)
    }
  }
  helper(list, 0)
}

// 3. Dopasowanie wzorca
def lengthMatch[A](list: List[A]): Int = {
  list match {
    case Nil    => 0
    case _ :: t => 1 + lengthMatch(t)
  }
}

// 4. Kolekcje
def lengthColl[A](list: List[A]): Int = {
  list.foldLeft(0)((acc, _) => acc + 1) // lub po prostu: list.length
}

@main def p04(): Unit = {
  val list = List(1, 1, 2, 3, 5, 8)
  println(s"Lista: $list")
  println(s"rekurencja:         ${lengthRec(list)}")
  println(s"rekurencja ogonowa: ${lengthTailRec(list)}")
  println(s"dopasowanie wzorca: ${lengthMatch(list)}")
  println(s"kolekcje:           ${lengthColl(list)}")
}
