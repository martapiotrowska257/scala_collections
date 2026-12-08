// Flatten a nested list structure.
// Example:
// scala> flatten(List(List(1, 1), 2, List(3, List(5, 8))))
// res0: List[Any] = List(1, 1, 2, 3, 5, 8)

import scala.annotation.tailrec

// 1. Rekurencja
def flattenRec(list: List[Any]): List[Any] = {
  if (list.isEmpty) Nil
  else if (list.head.isInstanceOf[List[?]]) {
    val sub = list.head.asInstanceOf[List[Any]]
    if (sub.isEmpty) flattenRec(list.tail)
    else flattenRec(sub.head :: sub.tail :: list.tail) // "rozpakowujemy" podlistę
  }
  else list.head :: flattenRec(list.tail)
}

// 2. Rekurencja ogonowa
def flattenTailRec(list: List[Any]): List[Any] = {
  @tailrec
  def helper(curr: List[Any], acc: List[Any]): List[Any] = {
    curr match {
      case Nil               => acc.reverse
      case Nil :: t          => helper(t, acc)
      case (h :: rest) :: t  => helper(h :: rest :: t, acc) // "rozpakowujemy" podlistę
      case h :: t            => helper(t, h :: acc)
    }
  }
  helper(list, Nil)
}

// 3. Dopasowanie wzorca
def flattenMatch(list: List[Any]): List[Any] = {
  list match {
    case Nil              => Nil
    case Nil :: t         => flattenMatch(t)
    case (h :: rest) :: t => flattenMatch(h :: rest :: t) // "rozpakowujemy" podlistę
    case h :: t           => h :: flattenMatch(t)
  }
}

// 4. Kolekcje
def flattenColl(list: List[Any]): List[Any] = {
  Iterator
    .iterate(list)(_.flatMap {
      case l: List[?] => l
      case x          => List(x)
    })
    .find(_.forall(x => !x.isInstanceOf[List[?]]))
    .getOrElse(Nil)
}

@main def p07(): Unit = {
  val list = List(List(1, 1), 2, List(3, List(5, 8)))
  println(s"Lista: $list")
  println(s"rekurencja:         ${flattenRec(list)}")
  println(s"rekurencja ogonowa: ${flattenTailRec(list)}")
  println(s"dopasowanie wzorca: ${flattenMatch(list)}")
  println(s"kolekcje:           ${flattenColl(list)}")
}
