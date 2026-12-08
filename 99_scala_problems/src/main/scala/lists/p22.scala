// Create a list containing all integers within a given range.
// Example:
// scala> range(4, 9)
// res0: List[Int] = List(4, 5, 6, 7, 8, 9)

import scala.annotation.tailrec

// 1. Rekurencja
def rangeRec(start: Int, end: Int): List[Int] = {
  if (start > end) Nil
  else start :: rangeRec(start + 1, end)
}

// 2. Rekurencja ogonowa (budujemy od końca - nie trzeba odwracać wyniku)
def rangeTailRec(start: Int, end: Int): List[Int] = {
  @tailrec
  def helper(k: Int, acc: List[Int]): List[Int] = {
    k match {
      case k if (k < start) => acc
      case k                => helper(k - 1, k :: acc)
    }
  }
  helper(end, Nil)
}

// 3. Dopasowanie wzorca
def rangeMatch(start: Int, end: Int): List[Int] = {
  (start, end) match {
    case (s, e) if (s > e) => Nil
    case (s, e)            => s :: rangeMatch(s + 1, e)
  }
}

// 4. Kolekcje
def rangeColl(start: Int, end: Int): List[Int] = {
  (start to end).toList // lub: List.range(start, end + 1)
}

@main def p22(): Unit = {
  println("Zakres: 4..9")
  println(s"rekurencja:         ${rangeRec(4, 9)}")
  println(s"rekurencja ogonowa: ${rangeTailRec(4, 9)}")
  println(s"dopasowanie wzorca: ${rangeMatch(4, 9)}")
  println(s"kolekcje:           ${rangeColl(4, 9)}")
}
