// Extract a given number of randomly selected elements from a list.
// Example:
// scala> randomSelect(3, List('a, 'b, 'c, 'd, 'f, 'g, 'h))
// res0: List[Symbol] = List('e, 'd, 'a)
//
// Uwaga: symbole ('a) są w Scali 3 przestarzałe - zamiast nich używamy znaków ('a').
// Każdy wariant korzysta z odpowiadającego mu wariantu funkcji removeAt z P20.

import scala.annotation.tailrec
import scala.util.Random

// Generator liczb pseudolosowych (liniowy generator kongruencyjny) - tylko arytmetyka na Int
// (przepełnienie daje obliczenia modulo 2^32), bo w wariancie z rekurencją ogonową
// nie korzystamy z gotowych modułów (scala.util.Random).
def nextSeed(seed: Int): Int = seed * 1103515245 + 12345

// 1. Rekurencja
def randomSelectRec[A](n: Int, list: List[A]): List[A] = {
  if (n <= 0 || list.isEmpty) Nil
  else {
    removeAtRec(Random.nextInt(list.length), list) match {
      case Some((rest, removed)) => removed :: randomSelectRec(n - 1, rest)
      case None                  => Nil
    }
  }
}

// 2. Rekurencja ogonowa
def randomSelectTailRec[A](n: Int, list: List[A], seed: Int): List[A] = {
  @tailrec
  def helper(k: Int, curr: List[A], seed: Int, acc: List[A]): List[A] = {
    (k, curr) match {
      case (k, _) if (k <= 0) => acc
      case (_, Nil)           => acc
      case _ =>
        val next = nextSeed(seed)
        removeAtTailRec(((next / 65536) % curr.length + curr.length) % curr.length, curr) match {
          case Some((rest, removed)) => helper(k - 1, rest, next, removed :: acc)
          case None                  => acc
        }
    }
  }
  helper(n, list, seed, Nil)
}

// 3. Dopasowanie wzorca
def randomSelectMatch[A](n: Int, list: List[A]): List[A] = {
  (n, list) match {
    case (k, _) if (k <= 0) => Nil
    case (_, Nil)           => Nil
    case (k, l) =>
      removeAtMatch(Random.nextInt(l.length), l) match {
        case Some((rest, removed)) => removed :: randomSelectMatch(k - 1, rest)
        case None                  => Nil
      }
  }
}

// 4. Kolekcje
def randomSelectColl[A](n: Int, list: List[A]): List[A] = {
  Random.shuffle(list).take(n)
}

@main def p23(): Unit = {
  val list = List('a', 'b', 'c', 'd', 'f', 'g', 'h')
  println(s"Lista: $list, n = 3")
  println(s"rekurencja:         ${randomSelectRec(3, list)}")
  println(s"rekurencja ogonowa: ${randomSelectTailRec(3, list, System.nanoTime().toInt)}")
  println(s"dopasowanie wzorca: ${randomSelectMatch(3, list)}")
  println(s"kolekcje:           ${randomSelectColl(3, list)}")
}
