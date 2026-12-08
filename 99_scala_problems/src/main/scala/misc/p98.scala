// Nonograms.
// Around 1994, a certain kind of puzzles was very popular in England.  The “Sunday Telegraph” newspaper wrote: “Nonograms are puzzles from Japan and are currently published each week only in The Sunday Telegraph.  Simply use your logic and skill to complete the grid and reveal a picture or diagram.” As a programmer, you are in a better situation: you can have your computer do the work!  Just write a little program ;-).
// The puzzle goes like this: Essentially, each row and column of a rectangular bitmap is annotated with the respective lengths of its distinct strings of occupied cells.  The person who solves the puzzle must complete the bitmap given only these lengths.
// Problem statement:          Solution: 
// |_|_|_|_|_|_|_|_| 3         |_|X|X|X|_|_|_|_| 3
// |_|_|_|_|_|_|_|_| 2 1       |X|X|_|X|_|_|_|_| 2 1
// |_|_|_|_|_|_|_|_| 3 2       |_|X|X|X|_|_|X|X| 3 2
// |_|_|_|_|_|_|_|_| 2 2       |_|_|X|X|_|_|X|X| 2 2
// |_|_|_|_|_|_|_|_| 6         |_|_|X|X|X|X|X|X| 6
// |_|_|_|_|_|_|_|_| 1 5       |X|_|X|X|X|X|X|_| 1 5
// |_|_|_|_|_|_|_|_| 6         |X|X|X|X|X|X|_|_| 6
// |_|_|_|_|_|_|_|_| 1         |_|_|_|_|X|_|_|_| 1
// |_|_|_|_|_|_|_|_| 2         |_|_|_|X|X|_|_|_| 2
//  1 3 1 7 5 3 4 3             1 3 1 7 5 3 4 3
//  2 1 5 1                     2 1 5 1
// For the example above, the problem can be stated as the two lists [[3],[2,1],[3,2],[2,2],[6],[1,5],[6],[1],[2]] and [[1,2],[3,1],[1,5],[7,1],[5],[3],[4],[3]] which give the “solid” lengths of the rows and columns, top-to-bottom and left-to-right, respectively.  Published puzzles are larger than this example, e.g. 25×20, and apparently always have unique solutions.
//
// Plansza to lista wierszy, wiersz to lista wartości logicznych (true = zamalowane pole).
// Wszystkie warianty:
//  1) dla każdego wiersza generują wszystkie ułożenia zgodne z jego opisem,
//  2) wybierają ułożenia wiersz po wierszu, odrzucając od razu te, przy których początek
//     którejś kolumny jest już sprzeczny z jej opisem,
//  3) po wybraniu wszystkich wierszy sprawdzają, czy kolumny dokładnie zgadzają się z opisem.

import scala.annotation.tailrec

// Czy komórki (początek kolumny albo cała kolumna, gdy complete = true) są zgodne z opisem clue.
// curr - długość aktualnie trwającego ciągu zamalowanych pól.
// Wersja z rekurencją ogonową i dopasowaniem wzorca - używana w wariantach 2 i 3.
@tailrec
def nonogramLineOk(cells: List[Boolean], clue: List[Int], curr: Int, complete: Boolean): Boolean = {
  (cells, clue) match {
    case (true :: t, c :: _) if (curr + 1 <= c)          => nonogramLineOk(t, clue, curr + 1, complete)
    case (true :: _, _)                                  => false
    case (false :: t, c :: cs) if (curr > 0 && curr == c) => nonogramLineOk(t, cs, 0, complete)
    case (false :: _, _) if (curr > 0)                   => false
    case (false :: t, _)                                 => nonogramLineOk(t, clue, 0, complete)
    case (Nil, _) if (!complete)                         => true
    case (Nil, Nil)                                      => curr == 0
    case (Nil, c :: Nil)                                 => curr == c
    case (Nil, _)                                        => false
  }
}

// 1. Rekurencja
def rowOptionsRec(clue: List[Int], width: Int): List[List[Boolean]] = {
  // k kopii v doklejonych na początek listy rest
  def fill(k: Int, v: Boolean, rest: List[Boolean]): List[Boolean] = {
    if (k <= 0) rest
    else v :: fill(k - 1, v, rest)
  }
  if (clue.isEmpty) List(List.fill(width)(false))
  else {
    val minLen = clue.sum + clue.length - 1
    if (minLen > width) Nil
    else
      (0 to width - minLen).toList.flatMap(offset => {
        // offset pustych pól, clue.head zamalowanych i (jeśli są dalsze ciągi) jedno puste pole
        val gap = if (clue.tail.isEmpty) 0 else 1
        rowOptionsRec(clue.tail, width - offset - clue.head - gap).map(rest =>
          fill(offset, false, fill(clue.head, true, fill(gap, false, rest)))
        )
      })
  }
}

def solveNonogramRec(rowClues: List[List[Int]], colClues: List[List[Int]]): Option[List[List[Boolean]]] = {
  val width = colClues.length
  // wiersze trzymamy w odwróconej kolejności (nowy wiersz dokładamy na początek przez ::)
  def columnsOk(revRows: List[List[Boolean]], complete: Boolean): Boolean = {
    val rows = revRows.reverse
    def check(j: Int, clues: List[List[Int]]): Boolean = {
      if (clues.isEmpty) true
      else nonogramLineOk(rows.map(_(j)), clues.head, 0, complete) && check(j + 1, clues.tail)
    }
    check(0, colClues)
  }
  def solve(options: List[List[List[Boolean]]], revRows: List[List[Boolean]]): Option[List[List[Boolean]]] = {
    if (options.isEmpty) { if (columnsOk(revRows, true)) Some(revRows.reverse) else None }
    else {
      def tryRows(cands: List[List[Boolean]]): Option[List[List[Boolean]]] = {
        if (cands.isEmpty) None
        else {
          val newRevRows = cands.head :: revRows
          val result     = if (columnsOk(newRevRows, false)) solve(options.tail, newRevRows) else None
          if (result.isDefined) result else tryRows(cands.tail)
        }
      }
      tryRows(options.head)
    }
  }
  solve(rowClues.map(rowOptionsRec(_, width)), Nil)
}

// 2. Rekurencja ogonowa (None, gdy brak rozwiązania)
def solveNonogramTailRec(rowClues: List[List[Int]], colClues: List[List[Int]]): Option[List[List[Boolean]]] = {
  type Row = List[Boolean]

  @tailrec
  def repeat(k: Int, v: Boolean, acc: Row): Row = {
    k match {
      case k if (k <= 0) => acc
      case k             => repeat(k - 1, v, v :: acc)
    }
  }
  @tailrec
  def prependAll(revFront: Row, acc: Row): Row = {
    revFront match {
      case Nil    => acc
      case h :: t => prependAll(t, h :: acc)
    }
  }
  @tailrec
  def sum(l: List[Int], acc: Int): Int = {
    l match {
      case Nil    => acc
      case h :: t => sum(t, acc + h)
    }
  }
  // Ułożenia wiersza: stos stanów (odwrócony początek wiersza, pozostały opis, pozostała szerokość).
  @tailrec
  def pushOffsets(offset: Int, maxOffset: Int, rev: Row, c: Int, cs: List[Int], w: Int,
                  stack: List[(Row, List[Int], Int)]): List[(Row, List[Int], Int)] = {
    (offset, cs) match {
      case (o, _) if (o > maxOffset) => stack
      case (o, Nil) =>
        pushOffsets(o + 1, maxOffset, rev, c, cs, w, (repeat(c, true, repeat(o, false, rev)), cs, w - o - c) :: stack)
      case (o, _) =>
        pushOffsets(o + 1, maxOffset, rev, c, cs, w, (false :: repeat(c, true, repeat(o, false, rev)), cs, w - o - c - 1) :: stack)
    }
  }
  @tailrec
  def rowOptions(stack: List[(Row, List[Int], Int)], acc: List[Row]): List[Row] = {
    stack match {
      case Nil                     => acc
      case (rev, Nil, w) :: t      => rowOptions(t, prependAll(rev, repeat(w, false, Nil)) :: acc)
      case (rev, c :: cs, w) :: t  =>
        rowOptions(pushOffsets(0, w - (sum(c :: cs, 0) + (c :: cs).length - 1), rev, c, cs, w, t), acc)
    }
  }
  @tailrec
  def allRowOptions(clues: List[List[Int]], width: Int, acc: List[List[Row]]): List[List[Row]] = {
    clues match {
      case Nil    => acc.reverse
      case c :: t => allRowOptions(t, width, rowOptions((Nil, c, width) :: Nil, Nil) :: acc)
    }
  }
  @tailrec
  def nth(i: Int, row: Row): Boolean = {
    (i, row) match {
      case (0, h :: _) => h
      case (i, _ :: t) => nth(i - 1, t)
      case _           => false
    }
  }
  // kolumna j z wierszy podanych w odwróconej kolejności - wynik jest od góry do dołu
  @tailrec
  def column(j: Int, revRows: List[Row], acc: Row): Row = {
    revRows match {
      case Nil    => acc
      case r :: t => column(j, t, nth(j, r) :: acc)
    }
  }
  @tailrec
  def columnsOk(j: Int, revRows: List[Row], clues: List[List[Int]], complete: Boolean): Boolean = {
    clues match {
      case Nil => true
      case cl :: t if (nonogramLineOk(column(j, revRows, Nil), cl, 0, complete)) => columnsOk(j + 1, revRows, t, complete)
      case _ => false
    }
  }
  @tailrec
  def pushRows(cands: List[Row], revRows: List[Row], more: List[List[Row]],
               stack: List[(List[Row], List[List[Row]])]): List[(List[Row], List[List[Row]])] = {
    cands match {
      case Nil => stack
      case r :: t if (columnsOk(0, r :: revRows, colClues, false)) => pushRows(t, revRows, more, (r :: revRows, more) :: stack)
      case _ :: t => pushRows(t, revRows, more, stack)
    }
  }
  @tailrec
  def helper(stack: List[(List[Row], List[List[Row]])]): Option[List[Row]] = {
    stack match {
      case Nil                                                                => None
      case (revRows, Nil) :: _ if (columnsOk(0, revRows, colClues, true))     => Some(revRows.reverse)
      case (_, Nil) :: rest                                                   => helper(rest)
      case (revRows, opts :: more) :: rest                                    => helper(pushRows(opts, revRows, more, rest))
    }
  }
  helper((Nil, allRowOptions(rowClues, colClues.length, Nil)) :: Nil)
}

// 3. Dopasowanie wzorca
def rowOptionsMatch(clue: List[Int], width: Int): List[List[Boolean]] = {
  // k kopii v doklejonych na początek listy rest
  def fill(k: Int, v: Boolean, rest: List[Boolean]): List[Boolean] = {
    k match {
      case k if (k <= 0) => rest
      case k             => v :: fill(k - 1, v, rest)
    }
  }
  clue match {
    case Nil                                          => List(List.fill(width)(false))
    case c :: cs if (clue.sum + clue.length - 1 > width) => Nil
    case c :: cs =>
      // offset pustych pól, c zamalowanych i (jeśli są dalsze ciągi) jedno puste pole
      (0 to width - (clue.sum + clue.length - 1)).toList.flatMap(offset =>
        (cs match {
          case Nil => 0
          case _   => 1
        }) match {
          case gap =>
            rowOptionsMatch(cs, width - offset - c - gap).map(rest => fill(offset, false, fill(c, true, fill(gap, false, rest))))
        }
      )
  }
}

def solveNonogramMatch(rowClues: List[List[Int]], colClues: List[List[Int]]): Option[List[List[Boolean]]] = {
  // wiersze trzymamy w odwróconej kolejności (nowy wiersz dokładamy na początek przez ::)
  def columnsOk(revRows: List[List[Boolean]], complete: Boolean): Boolean = {
    val rows = revRows.reverse
    def check(j: Int, clues: List[List[Int]]): Boolean = {
      clues match {
        case Nil                                                         => true
        case cl :: t if (nonogramLineOk(rows.map(_(j)), cl, 0, complete)) => check(j + 1, t)
        case _                                                           => false
      }
    }
    check(0, colClues)
  }
  def solve(options: List[List[List[Boolean]]], revRows: List[List[Boolean]]): Option[List[List[Boolean]]] = {
    options match {
      case Nil if (columnsOk(revRows, true)) => Some(revRows.reverse)
      case Nil                               => None
      case Nil :: _                          => None
      case (r :: rs) :: more =>
        (r :: revRows) match {
          case newRevRows if (columnsOk(newRevRows, false)) =>
            solve(more, newRevRows) match {
              case Some(solution) => Some(solution)
              case None           => solve(rs :: more, revRows)
            }
          case _ => solve(rs :: more, revRows)
        }
    }
  }
  solve(rowClues.map(rowOptionsMatch(_, colClues.length)), Nil)
}

// 4. Kolekcje (bez rekurencji: ułożenia wierszy z masek bitowych, wiersze dokładane przez foldLeft)
def runsColl(cells: List[Boolean]): List[Int] = {
  cells
    .foldLeft((List.empty[Int], 0))((state, cell) =>
      (state, cell) match {
        case ((acc, curr), true)             => (acc, curr + 1)
        case ((acc, curr), false) if curr > 0 => (curr :: acc, 0)
        case (st, false)                     => st
      }
    ) match {
    case (acc, 0)    => acc.reverse
    case (acc, curr) => (curr :: acc).reverse // ciąg kończący się na ostatnim polu
  }
}

def rowOptionsColl(clue: List[Int], width: Int): List[List[Boolean]] = {
  (0 until (1 << width)).toList
    .map(mask => (0 until width).toList.map(i => ((mask >> (width - 1 - i)) & 1) == 1))
    .filter(row => runsColl(row) == clue)
}

def columnPrefixOkColl(col: List[Boolean], clue: List[Int]): Boolean = {
  val runs = runsColl(col)
  if (col.lastOption.contains(true))
    runs.length <= clue.length && runs.init == clue.take(runs.length - 1) && runs.last <= clue(runs.length - 1)
  else runs == clue.take(runs.length)
}

def solveNonogramColl(rowClues: List[List[Int]], colClues: List[List[Int]]): Option[List[List[Boolean]]] = {
  rowClues
    .map(rowOptionsColl(_, colClues.length))
    // częściowe rozwiązania trzymamy z wierszami w odwróconej kolejności (nowy wiersz dokładamy przez ::)
    .foldLeft(List(List.empty[List[Boolean]]))((partials, options) =>
      partials
        .flatMap(revRows => options.map(_ :: revRows))
        .filter(revRows => revRows.reverse.transpose.zip(colClues).forall((col, clue) => columnPrefixOkColl(col, clue)))
    )
    .map(_.reverse)
    .find(rows => rows.transpose.map(runsColl) == colClues)
}

def showNonogram(rows: List[List[Boolean]], rowClues: List[List[Int]], colClues: List[List[Int]]): String = {
  val grid = rows.zip(rowClues).map((row, clue) => row.map(if (_) "X" else "_").mkString("|", "|", "| ") + clue.mkString(" "))
  val bottom = (0 until colClues.map(_.length).max).toList.map(i =>
    colClues.map(c => c.lift(i).map(_.toString).getOrElse(" ")).mkString(" ", " ", "")
  )
  grid.foldRight(bottom)(_ :: _).mkString("\n")
}

@main def p98(): Unit = {
  val rowClues = List(List(3), List(2, 1), List(3, 2), List(2, 2), List(6), List(1, 5), List(6), List(1), List(2))
  val colClues = List(List(1, 2), List(3, 1), List(1, 5), List(7, 1), List(5), List(3), List(4), List(3))
  val rec  = solveNonogramRec(rowClues, colClues)
  val tail = solveNonogramTailRec(rowClues, colClues)
  val pat  = solveNonogramMatch(rowClues, colClues)
  val coll = solveNonogramColl(rowClues, colClues)
  println("Rozwiązanie (rekurencja):")
  println(rec.map(showNonogram(_, rowClues, colClues)).getOrElse("brak rozwiązania"))
  println(s"\nrekurencja ogonowa daje to samo rozwiązanie: ${rec == tail}")
  println(s"dopasowanie wzorca daje to samo rozwiązanie: ${rec == pat}")
  println(s"kolekcje daje to samo rozwiązanie:           ${rec == coll}")
}
