// Sudoku.
// Sudoku puzzles go like this:
// Problem statement                Solution
// .  .  4 | 8  .  . | .  1  7      9  3  4 | 8  2  5 | 6  1  7
//         |         |                      |         |
// 6  7  . | 9  .  . | .  .  .      6  7  2 | 9  1  4 | 8  5  3
//         |         |                      |         |
// 5  .  8 | .  3  . | .  .  4      5  1  8 | 6  3  7 | 9  2  4
// --------+---------+--------      --------+---------+--------
// 3  .  . | 7  4  . | 1  .  .      3  2  5 | 7  4  8 | 1  6  9
//         |         |                      |         |
// .  6  9 | .  .  . | 7  8  .      4  6  9 | 1  5  3 | 7  8  2
//         |         |                      |         |
// .  .  1 | .  6  9 | .  .  5      7  8  1 | 2  6  9 | 4  3  5
// --------+---------+--------      --------+---------+--------
// 1  .  . | .  8  . | 3  .  6      1  9  7 | 5  8  2 | 3  4  6
//         |         |                      |         |
// .  .  . | .  .  6 | .  9  1      8  5  3 | 4  7  6 | 2  9  1
//         |         |                      |         |
// 2  4  . | .  .  1 | 5  .  .      2  4  6 | 3  9  1 | 5  7  8
// Every spot in the puzzle belongs to a (horizontal) row and a (vertical) column, as well as to one single 3×3 square (which we call “square” for short).  At the beginning, some of the spots carry a single-digit number between 1 and 9.  The problem is to fill the missing spots with digits in such a way that every number between 1 and 9 appears exactly once in each row, in each column, and in each square.
//
// Plansza to lista 81 liczb (wiersz po wierszu), puste pole = 0.
// Pole o indeksie idx leży w wierszu r = idx / 9 i kolumnie c = idx % 9; k-te pole (k = 0..8):
//   jego wiersza:   r * 9 + k
//   jego kolumny:   k * 9 + c
//   jego kwadratu:  (r / 3 * 3 + k / 3) * 9 + (c / 3 * 3 + k % 3)
// Wszystkie warianty to przeszukiwanie z nawrotami: wypełniamy pierwsze puste pole każdą
// dozwoloną cyfrą (od najmniejszej) i rozwiązujemy dalej.

import scala.annotation.tailrec

// 1. Rekurencja
def validRec(board: List[Int], idx: Int, v: Int): Boolean = {
  val (r, c) = (idx / 9, idx % 9)
  def check(k: Int): Boolean = {
    if (k > 8) true
    else if (
      board(r * 9 + k) == v || board(k * 9 + c) == v ||
      board((r / 3 * 3 + k / 3) * 9 + (c / 3 * 3 + k % 3)) == v
    ) false
    else check(k + 1)
  }
  check(0)
}

def solveSudokuRec(board: List[Int]): Option[List[Int]] = {
  val idx = board.indexOf(0)
  def tryValue(v: Int): Option[List[Int]] = {
    if (v > 9) None
    else if (validRec(board, idx, v)) {
      val result = solveSudokuRec(board.updated(idx, v))
      if (result.isDefined) result else tryValue(v + 1)
    } else tryValue(v + 1)
  }
  if (idx < 0) Some(board)
  else tryValue(1)
}

// 2. Rekurencja ogonowa (jawny stos plansz; None, gdy brak rozwiązania)
def solveSudokuTailRec(board: List[Int]): Option[List[Int]] = {
  @tailrec
  def nth(i: Int, l: List[Int]): Int = {
    (i, l) match {
      case (0, h :: _) => h
      case (i, _ :: t) => nth(i - 1, t)
      case _           => -1
    }
  }
  @tailrec
  def prependAll(revFront: List[Int], acc: List[Int]): List[Int] = {
    revFront match {
      case Nil    => acc
      case h :: t => prependAll(t, h :: acc)
    }
  }
  @tailrec
  def updated(i: Int, v: Int, l: List[Int], revFront: List[Int]): List[Int] = {
    (i, l) match {
      case (0, _ :: t) => prependAll(revFront, v :: t)
      case (i, h :: t) => updated(i - 1, v, t, h :: revFront)
      case _           => prependAll(revFront, Nil)
    }
  }
  @tailrec
  def firstEmpty(l: List[Int], i: Int): Int = {
    l match {
      case Nil      => -1
      case 0 :: _   => i
      case _ :: t   => firstEmpty(t, i + 1)
    }
  }
  @tailrec
  def valid(b: List[Int], idx: Int, v: Int, k: Int): Boolean = {
    k match {
      case k if (k > 8) => true
      case k if (
            nth(idx / 9 * 9 + k, b) == v || nth(k * 9 + idx % 9, b) == v ||
            nth((idx / 9 / 3 * 3 + k / 3) * 9 + (idx % 9 / 3 * 3 + k % 3), b) == v
          ) => false
      case k => valid(b, idx, v, k + 1)
    }
  }
  // kładzie na stos plansze z cyframi v, v-1, ..., 1 w polu idx (cyfra 1 trafia na wierzch)
  @tailrec
  def push(v: Int, b: List[Int], idx: Int, stack: List[List[Int]]): List[List[Int]] = {
    v match {
      case 0                          => stack
      case v if (valid(b, idx, v, 0)) => push(v - 1, b, idx, updated(idx, v, b, Nil) :: stack)
      case v                          => push(v - 1, b, idx, stack)
    }
  }
  @tailrec
  def helper(stack: List[List[Int]]): Option[List[Int]] = {
    stack match {
      case Nil => None
      case b :: rest =>
        firstEmpty(b, 0) match {
          case -1  => Some(b)
          case idx => helper(push(9, b, idx, rest))
        }
    }
  }
  helper(board :: Nil)
}

// 3. Dopasowanie wzorca
def candidatesMatch(board: List[Int], idx: Int): List[Int] = {
  val (r, c) = (idx / 9, idx % 9)
  def used(k: Int): List[Int] = {
    k match {
      case 9 => Nil
      case k =>
        board(r * 9 + k) :: board(k * 9 + c) :: board((r / 3 * 3 + k / 3) * 9 + (c / 3 * 3 + k % 3)) :: used(k + 1)
    }
  }
  val taken = used(0)
  (1 to 9).toList.filterNot(taken.contains)
}

def solveSudokuMatch(board: List[Int]): Option[List[Int]] = {
  def tryValues(idx: Int, values: List[Int]): Option[List[Int]] = {
    values match {
      case Nil => None
      case v :: rest =>
        solveSudokuMatch(board.updated(idx, v)) match {
          case Some(solution) => Some(solution)
          case None           => tryValues(idx, rest)
        }
    }
  }
  board.indexOf(0) match {
    case -1  => Some(board)
    case idx => tryValues(idx, candidatesMatch(board, idx))
  }
}

// 4. Kolekcje (przeszukiwanie w głąb bez rekurencji: Iterator.iterate na stosie plansz)
def candidatesColl(board: Vector[Int], idx: Int): List[Int] = {
  val (r, c) = (idx / 9, idx % 9)
  val used = (0 to 8)
    .flatMap(k => List(board(r * 9 + k), board(k * 9 + c), board((r / 3 * 3 + k / 3) * 9 + (c / 3 * 3 + k % 3))))
    .toSet
  (1 to 9).filterNot(used).toList
}

def solveSudokuColl(board: List[Int]): Option[List[Int]] = {
  Iterator
    .iterate(List(board.toVector))(stack =>
      stack match {
        case b :: rest =>
          val idx = b.indexOf(0)
          candidatesColl(b, idx).map(v => b.updated(idx, v)).foldRight(rest)(_ :: _)
        case Nil => Nil
      }
    )
    .find(stack => stack.isEmpty || !stack.head.contains(0))
    .flatMap(_.headOption)
    .map(_.toList)
}

// Zamiana zapisu z treści zadania na planszę i z powrotem
def parseSudoku(rows: List[String]): List[Int] = {
  rows.mkString.toList.map(ch => if (ch == '.') 0 else ch.asDigit)
}

def showSudoku(board: List[Int]): String = {
  board
    .map(d => if (d == 0) "." else d.toString)
    .grouped(9)
    .map(row => row.grouped(3).map(_.mkString("  ")).mkString(" | "))
    .grouped(3)
    .map(_.mkString("\n"))
    .mkString("\n--------+---------+--------\n")
}

@main def p97(): Unit = {
  val puzzle = parseSudoku(
    List(
      "..48...17",
      "67.9.....",
      "5.8.3...4",
      "3..74.1..",
      ".69...78.",
      "..1.69..5",
      "1...8.3.6",
      ".....6.91",
      "24...15.."
    )
  )
  println("Zagadka:")
  println(showSudoku(puzzle))
  println("\nRozwiązanie (rekurencja):")
  println(solveSudokuRec(puzzle).map(showSudoku).getOrElse("brak rozwiązania"))
  val tail  = solveSudokuTailRec(puzzle)
  val pat   = solveSudokuMatch(puzzle)
  val coll  = solveSudokuColl(puzzle)
  val rec   = solveSudokuRec(puzzle)
  println(s"\nrekurencja ogonowa daje to samo rozwiązanie: ${rec == tail}")
  println(s"dopasowanie wzorca daje to samo rozwiązanie: ${rec == pat}")
  println(s"kolekcje daje to samo rozwiązanie:           ${rec == coll}")
}
