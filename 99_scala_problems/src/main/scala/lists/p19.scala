// Rotate a list N places to the left.
// Examples:
// scala> rotate(3, List('a, 'b, 'c, 'd, 'e, 'f, 'g, 'h, 'i, 'j, 'k))
// res0: List[Symbol] = List('d, 'e, 'f, 'g, 'h, 'i, 'j, 'k, 'a, 'b, 'c)
// scala> rotate(-2, List('a, 'b, 'c, 'd, 'e, 'f, 'g, 'h, 'i, 'j, 'k))
// res1: List[Symbol] = List('j, 'k, 'a, 'b, 'c, 'd, 'e, 'f, 'g, 'h, 'i)
//
// Uwaga: symbole ('a) są w Scali 3 przestarzałe - zamiast nich używamy znaków ('a').

import scala.annotation.tailrec

// 1. Rekurencja (obracamy listę o jedno miejsce, n razy)
def rotateRec[A](n: Int, list: List[A]): List[A] = {
  if (list.isEmpty) list
  else {
    val shift = ((n % list.length) + list.length) % list.length
    if (shift == 0) list
    else rotateRec(shift - 1, list.tail :+ list.head)
  }
}

// 2. Rekurencja ogonowa
def rotateTailRec[A](n: Int, list: List[A]): List[A] = {
  // przenosi k pierwszych elementów do akumulatora (w odwróconej kolejności)
  @tailrec
  def take(k: Int, curr: List[A], front: List[A]): (List[A], List[A]) = {
    (k, curr) match {
      case (k, h :: t) if (k > 0) => take(k - 1, t, h :: front)
      case _                      => (front.reverse, curr)
    }
  }
  // dokleja (odwróconą) listę revRest na początek listy acc
  @tailrec
  def prependAll(revRest: List[A], acc: List[A]): List[A] = {
    revRest match {
      case Nil    => acc
      case h :: t => prependAll(t, h :: acc)
    }
  }
  list match {
    case Nil => Nil
    case _ =>
      val len = list.length
      take(((n % len) + len) % len, list, Nil) match {
        case (front, back) => prependAll(back.reverse, front)
      }
  }
}

// 3. Dopasowanie wzorca (korzysta ze splitMatch z P17)
def rotateMatch[A](n: Int, list: List[A]): List[A] = {
  list match {
    case Nil => Nil
    case _ =>
      splitMatch(((n % list.length) + list.length) % list.length, list) match {
        case (front, back) => back ++ front
      }
  }
}

// 4. Kolekcje
def rotateColl[A](n: Int, list: List[A]): List[A] = {
  val shift = if (list.isEmpty) 0 else ((n % list.length) + list.length) % list.length
  list.drop(shift) ++ list.take(shift)
}

@main def p19(): Unit = {
  val list = List('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j', 'k')
  println(s"Lista: $list")
  List(3, -2).map(n =>
    println(s"n = $n")
    println(s"  rekurencja:         ${rotateRec(n, list)}")
    println(s"  rekurencja ogonowa: ${rotateTailRec(n, list)}")
    println(s"  dopasowanie wzorca: ${rotateMatch(n, list)}")
    println(s"  kolekcje:           ${rotateColl(n, list)}")
  )
}
