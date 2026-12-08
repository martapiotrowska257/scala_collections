// Gray code.
// An n-bit Gray code is a sequence of n-bit strings constructed according to certain rules.
// For example,
// n = 1: C(1) = (“0”, “1”).
// n = 2: C(2) = (“00”, “01”, “11”, “10”).
// n = 3: C(3) = (“000”, “001”, “011”, “010”, “110”, “111”, “101”, “100”).
// Find out the construction rules and write a function to generate Gray codes.
// scala> gray(3)
// res0 List[String] = List(000, 001, 011, 010, 110, 111, 101, 100)
// See if you can use memoization to make the function more efficient.
//
// Reguła: C(n) = "0" + każdy kod z C(n-1), a następnie "1" + każdy kod z odwróconego C(n-1).

import scala.annotation.tailrec

// 1. Rekurencja
def grayRec(n: Int): List[String] = {
  // dokłada prefix do każdego kodu z listy l, wynik dokleja na początek listy rest
  def prefixAll(prefix: String, l: List[String], rest: List[String]): List[String] = {
    if (l.isEmpty) rest
    else (prefix + l.head) :: prefixAll(prefix, l.tail, rest)
  }
  if (n <= 0) List("")
  else {
    val prev = grayRec(n - 1)
    prefixAll("0", prev, prefixAll("1", prev.reverse, Nil))
  }
}

// 2. Rekurencja ogonowa (budujemy C(1), C(2), ..., C(n) - każdy kolejny z poprzedniego)
def grayTailRec(n: Int): List[String] = {
  // dokłada (prefix + x) na początek out dla każdego x z listy - wynik jest odwrócony
  @tailrec
  def prefixOnto(list: List[String], prefix: String, out: List[String]): List[String] = {
    list match {
      case Nil    => out
      case h :: t => prefixOnto(t, prefix, (prefix + h) :: out)
    }
  }
  @tailrec
  def helper(k: Int, acc: List[String]): List[String] = {
    k match {
      case k if (k >= n) => acc
      case k             => helper(k + 1, prefixOnto(acc.reverse, "1", prefixOnto(acc, "0", Nil)).reverse)
    }
  }
  helper(0, "" :: Nil)
}

// 3. Dopasowanie wzorca
def grayMatch(n: Int): List[String] = {
  // dokłada prefix do każdego kodu z listy l, wynik dokleja na początek listy rest
  def prefixAll(prefix: String, l: List[String], rest: List[String]): List[String] = {
    l match {
      case Nil    => rest
      case h :: t => (prefix + h) :: prefixAll(prefix, t, rest)
    }
  }
  n match {
    case k if (k <= 0) => List("")
    case k =>
      grayMatch(k - 1) match {
        case prev => prefixAll("0", prev, prefixAll("1", prev.reverse, Nil))
      }
  }
}

// 4. Kolekcje + memoizacja: leniwa lista wszystkich kodów Graya - każdy C(n) liczony jest tylko raz
// i zapamiętywany, kolejne wywołania gray(n) korzystają z już obliczonych wartości.
lazy val grayCodes: LazyList[List[String]] =
  LazyList.iterate(List(""))(prev => prev.map("0" + _).foldRight(prev.reverse.map("1" + _))(_ :: _))

def grayColl(n: Int): List[String] = grayCodes(math.max(n, 0))

@main def p49(): Unit = {
  println("Kod Graya dla n = 3")
  println(s"rekurencja:         ${grayRec(3)}")
  println(s"rekurencja ogonowa: ${grayTailRec(3)}")
  println(s"dopasowanie wzorca: ${grayMatch(3)}")
  println(s"kolekcje:           ${grayColl(3)}")
}
