// Generate a random permutation of the elements of a list.
// Hint: Use the solution of problem P23.
// Example:
// scala> randomPermute(List('a, 'b, 'c, 'd, 'e, 'f))
// res0: List[Symbol] = List('b, 'a, 'd, 'c, 'e, 'f)
//
// Uwaga: symbole ('a) są w Scali 3 przestarzałe - zamiast nich używamy znaków ('a').
// Każdy wariant korzysta z odpowiadającego mu wariantu funkcji randomSelect z P23.

import scala.util.Random

// 1. Rekurencja
def randomPermuteRec[A](list: List[A]): List[A] = {
  randomSelectRec(list.length, list)
}

// 2. Rekurencja ogonowa
def randomPermuteTailRec[A](list: List[A], seed: Int): List[A] = {
  randomSelectTailRec(list.length, list, seed)
}

// 3. Dopasowanie wzorca
def randomPermuteMatch[A](list: List[A]): List[A] = {
  list match {
    case Nil | _ :: Nil => list
    case _              => randomSelectMatch(list.length, list)
  }
}

// 4. Kolekcje
def randomPermuteColl[A](list: List[A]): List[A] = {
  list.map(x => (Random.nextDouble(), x)).sortBy(_._1).map(_._2) // lub: Random.shuffle(list)
}

@main def p25(): Unit = {
  val list = List('a', 'b', 'c', 'd', 'e', 'f')
  println(s"Lista: $list")
  println(s"rekurencja:         ${randomPermuteRec(list)}")
  println(s"rekurencja ogonowa: ${randomPermuteTailRec(list, System.nanoTime().toInt)}")
  println(s"dopasowanie wzorca: ${randomPermuteMatch(list)}")
  println(s"kolekcje:           ${randomPermuteColl(list)}")
}
