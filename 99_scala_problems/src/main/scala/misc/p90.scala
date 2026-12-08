// Eight queens problem
// This is a classical problem in computer science.  The objective is to place eight queens on a chessboard so that no two queens are attacking each other; i.e., no two queens are in the same row, the same column, or on the same diagonal.
// Hint: Represent the positions of the queens as a list of numbers 1..N.  Example: List(4, 2, 7, 3, 6, 8, 5, 1) means that the queen in the first column is in row 4, the queen in the second column is in row 2, etc. Use the generate-and-test paradigm.
//
// Rozwiązanie: lista wierszy hetmanów w kolejnych kolumnach. W wariantach rekurencyjnych hetmany
// stawiamy kolumna po kolumnie (lista budowana od ostatniej kolumny), sprawdzając, czy nowy hetman
// w wierszu r nie bije żadnego z poprzednich - poprzednik w odległości d kolumn bije go,
// jeśli stoi w tym samym wierszu lub w wierszu r ± d.

import scala.annotation.tailrec

// 1. Rekurencja
def queensRec(n: Int): List[List[Int]] = {
  def safe(r: Int, placed: List[Int], d: Int): Boolean = {
    if (placed.isEmpty) true
    else if (placed.head == r || (placed.head - r).abs == d) false
    else safe(r, placed.tail, d + 1)
  }
  def place(k: Int): List[List[Int]] = {
    if (k == 0) List(Nil)
    else place(k - 1).flatMap(placed => (1 to n).toList.filter(r => safe(r, placed, 1)).map(r => r :: placed))
  }
  place(n).map(_.reverse)
}

// 2. Rekurencja ogonowa (przeszukiwanie w głąb z jawnym stosem częściowych ustawień)
def queensTailRec(n: Int): List[List[Int]] = {
  @tailrec
  def safe(r: Int, placed: List[Int], d: Int): Boolean = {
    placed match {
      case Nil                                       => true
      case h :: _ if (h == r || h - r == d || r - h == d) => false
      case _ :: t                                    => safe(r, t, d + 1)
    }
  }
  // kładzie na stos ustawienia z hetmanem w wierszach r, r-1, ..., 1 (wiersz 1 trafia na wierzch)
  @tailrec
  def push(r: Int, placed: List[Int], stack: List[List[Int]]): List[List[Int]] = {
    r match {
      case 0                          => stack
      case r if (safe(r, placed, 1)) => push(r - 1, placed, (r :: placed) :: stack)
      case r                          => push(r - 1, placed, stack)
    }
  }
  @tailrec
  def helper(stack: List[List[Int]], acc: List[List[Int]]): List[List[Int]] = {
    stack match {
      case Nil                                     => acc.reverse
      case placed :: rest if (placed.length == n) => helper(rest, placed.reverse :: acc)
      case placed :: rest                          => helper(push(n, placed, rest), acc)
    }
  }
  helper(Nil :: Nil, Nil)
}

// 3. Dopasowanie wzorca
def queensMatch(n: Int): List[List[Int]] = {
  def safe(r: Int, placed: List[Int], d: Int): Boolean = {
    placed match {
      case Nil                                          => true
      case h :: _ if (h == r || (h - r).abs == d)       => false
      case _ :: t                                       => safe(r, t, d + 1)
    }
  }
  def place(k: Int): List[List[Int]] = {
    k match {
      case 0 => List(Nil)
      case k =>
        place(k - 1).flatMap(placed => (1 to n).toList.collect { case r if safe(r, placed, 1) => r :: placed })
    }
  }
  place(n).map(_.reverse)
}

// 4. Kolekcje (generuj i testuj: wszystkie permutacje 1..n - wiersze i kolumny są wtedy różne,
// sprawdzamy więc tylko przekątne każdej pary hetmanów)
def queensColl(n: Int): List[List[Int]] = {
  (1 to n).toList.permutations
    .filter(perm =>
      perm.zipWithIndex.combinations(2).forall {
        case List((r1, c1), (r2, c2)) => (r1 - r2).abs != (c1 - c2).abs
        case _                        => true
      }
    )
    .toList
    .sortBy(_.mkString(","))
}

@main def p90(): Unit = {
  def show(res: List[List[Int]]): String = s"${res.length} rozwiązań, pierwsze: ${res.head}"
  println("Problem 8 hetmanów")
  println(s"rekurencja:         ${show(queensRec(8))}")
  println(s"rekurencja ogonowa: ${show(queensTailRec(8))}")
  println(s"dopasowanie wzorca: ${show(queensMatch(8))}")
  println(s"kolekcje:           ${show(queensColl(8))}")
}
