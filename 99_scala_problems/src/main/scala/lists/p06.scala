// Find out whether a list is a palindrome.
// Example:
// scala> isPalindrome(List(1, 2, 3, 2, 1))
// res0: Boolean = true

import scala.annotation.tailrec

// 1. Rekurencja
def isPalindromeRec[A](list: List[A]): Boolean = {
  if (list.length < 2) true
  else (list.head == list.last) && isPalindromeRec(list.tail.init)
}

// 2. Rekurencja ogonowa
def isPalindromeTailRec[A](list: List[A]): Boolean = {
  @tailrec
  def helper(curr: List[A], rev: List[A]): Boolean = {
    (curr, rev) match {
      case (Nil, Nil)                     => true
      case (x :: xs, y :: ys) if (x == y) => helper(xs, ys)
      case _                              => false
    }
  }
  helper(list, list.reverse)
}

// 3. Dopasowanie wzorca
def isPalindromeMatch[A](list: List[A]): Boolean = {
  list match {
    case Nil | _ :: Nil              => true
    case h :: (mid :+ l) if (h == l) => isPalindromeMatch(mid)
    case _                           => false
  }
}

// 4. Kolekcje
def isPalindromeColl[A](list: List[A]): Boolean = {
  list.zip(list.reverse).forall((a, b) => a == b) // lub: list == list.reverse
}

@main def p06(): Unit = {
  val lists = List(List(1, 2, 3, 2, 1), List(1, 2, 3, 4), List(1, 2, 2, 1), List())
  println(
    lists
      .map(list =>
        s"""Lista: $list
           |  rekurencja:         ${isPalindromeRec(list)}
           |  rekurencja ogonowa: ${isPalindromeTailRec(list)}
           |  dopasowanie wzorca: ${isPalindromeMatch(list)}
           |  kolekcje:           ${isPalindromeColl(list)}""".stripMargin
      )
      .mkString("\n")
  )
}
