// Knight’s tour.
// Another famous problem is this one: How can a knight jump on an N×N chessboard in such a way that it visits every square exactly once?
// Hints: Represent the squares by pairs of their coordinates of the form (X,Y), where both X and Y are integers between 1 and N. (Alternately, define a Point class for the same purpose.)  Write a function jumps(N,(X,Y)) to list the squares that a knight can jump to from (X,Y) on a N×N chessboard.  And finally, represent the solution of our problem as a list of knight positions (the knight’s tour).
// It might be nice to find more than one tour, but a computer will take a long time trying to find them all at once.  Can you make a lazy list that only calculates the tours as needed?
// Can you find only “closed tours”, where the knight can jump from its final position back to its starting position?
//
// Pola reprezentujemy parami (x, y). Przeszukiwanie z nawrotami przyspiesza heurystyka Warnsdorffa:
// najpierw próbujemy skoków na pola, z których jest najmniej dalszych (nieodwiedzonych) skoków.

import scala.annotation.tailrec

val knightMoves: List[(Int, Int)] = List((1, 2), (2, 1), (2, -1), (1, -2), (-1, -2), (-2, -1), (-2, 1), (-1, 2))

// 1. Rekurencja (pierwsza znaleziona trasa)
def jumpsRec(n: Int, pos: (Int, Int)): List[(Int, Int)] = {
  def helper(moves: List[(Int, Int)]): List[(Int, Int)] = {
    if (moves.isEmpty) Nil
    else {
      val (x, y) = (pos._1 + moves.head._1, pos._2 + moves.head._2)
      if (x >= 1 && x <= n && y >= 1 && y <= n) (x, y) :: helper(moves.tail)
      else helper(moves.tail)
    }
  }
  helper(knightMoves)
}

def knightsTourRec(n: Int, start: (Int, Int)): Option[List[(Int, Int)]] = {
  def degree(p: (Int, Int), path: List[(Int, Int)]): Int = jumpsRec(n, p).count(q => !path.contains(q))
  def tryMoves(cands: List[(Int, Int)], path: List[(Int, Int)]): Option[List[(Int, Int)]] = {
    if (cands.isEmpty) None
    else {
      val result = tour(cands.head :: path)
      if (result.isDefined) result else tryMoves(cands.tail, path)
    }
  }
  def tour(path: List[(Int, Int)]): Option[List[(Int, Int)]] = {
    if (path.length == n * n) Some(path.reverse)
    else tryMoves(jumpsRec(n, path.head).filterNot(path.contains).sortBy(degree(_, path)), path)
  }
  tour(List(start))
}

// 2. Rekurencja ogonowa (pierwsza znaleziona trasa; None, gdy trasa nie istnieje)
def jumpsTailRec(n: Int, pos: (Int, Int)): List[(Int, Int)] = {
  @tailrec
  def helper(moves: List[(Int, Int)], acc: List[(Int, Int)]): List[(Int, Int)] = {
    (pos, moves) match {
      case (_, Nil) => acc.reverse
      case ((x, y), (dx, dy) :: t) if (x + dx >= 1 && x + dx <= n && y + dy >= 1 && y + dy <= n) =>
        helper(t, (x + dx, y + dy) :: acc)
      case (_, _ :: t) => helper(t, acc)
    }
  }
  helper(knightMoves, Nil)
}

def knightsTourTailRec(n: Int, start: (Int, Int)): Option[List[(Int, Int)]] = {
  type Pos = (Int, Int)

  @tailrec
  def contains(p: Pos, l: List[Pos]): Boolean = {
    l match {
      case Nil                => false
      case h :: _ if (h == p) => true
      case _ :: t             => contains(p, t)
    }
  }
  @tailrec
  def countFree(cands: List[Pos], path: List[Pos], acc: Int): Int = {
    cands match {
      case Nil                            => acc
      case h :: t if (contains(h, path)) => countFree(t, path, acc)
      case _ :: t                         => countFree(t, path, acc + 1)
    }
  }
  @tailrec
  def prependAll(revFront: List[(Int, Pos)], acc: List[(Int, Pos)]): List[(Int, Pos)] = {
    revFront match {
      case Nil    => acc
      case h :: t => prependAll(t, h :: acc)
    }
  }
  // wstawianie do listy par (stopień, pole) uporządkowanej rosnąco po stopniu
  @tailrec
  def insert(x: (Int, Pos), sorted: List[(Int, Pos)], revFront: List[(Int, Pos)]): List[(Int, Pos)] = {
    (x, sorted) match {
      case ((d, _), (hd, hp) :: t) if (hd <= d) => insert(x, t, (hd, hp) :: revFront)
      case _                                    => prependAll(revFront, x :: sorted)
    }
  }
  // wolne pola, na które można skoczyć, uporządkowane wg heurystyki Warnsdorffa
  @tailrec
  def candidates(cands: List[Pos], path: List[Pos], sorted: List[(Int, Pos)]): List[(Int, Pos)] = {
    cands match {
      case Nil                            => sorted
      case h :: t if (contains(h, path)) => candidates(t, path, sorted)
      case h :: t => candidates(t, path, insert((countFree(jumpsTailRec(n, h), path, 0), h), sorted, Nil))
    }
  }
  // kładzie na stos nowe ścieżki - revSorted jest odwrócone, więc najlepszy kandydat trafia na wierzch
  @tailrec
  def push(revSorted: List[(Int, Pos)], path: List[Pos], stack: List[List[Pos]]): List[List[Pos]] = {
    revSorted match {
      case Nil         => stack
      case (_, p) :: t => push(t, path, (p :: path) :: stack)
    }
  }
  @tailrec
  def helper(stack: List[List[Pos]]): Option[List[Pos]] = {
    stack match {
      case Nil                                       => None
      case path :: _ if (path.length == n * n)      => Some(path.reverse)
      case (pos :: visited) :: rest                  =>
        helper(push(candidates(jumpsTailRec(n, pos), pos :: visited, Nil).reverse, pos :: visited, rest))
      case Nil :: rest                               => helper(rest)
    }
  }
  helper((start :: Nil) :: Nil)
}

// 3. Dopasowanie wzorca (leniwa lista wszystkich tras - kolejne trasy liczone są dopiero na żądanie)
def jumpsMatch(n: Int, pos: (Int, Int)): List[(Int, Int)] = {
  knightMoves.collect {
    case (dx, dy) if (pos match { case (x, y) => x + dx >= 1 && x + dx <= n && y + dy >= 1 && y + dy <= n }) =>
      pos match { case (x, y) => (x + dx, y + dy) }
  }
}

// closed = true: szukamy tylko tras zamkniętych - odrzucamy gałęzie, w których wszyscy sąsiedzi
// pola startowego są już odwiedzeni (wtedy nie da się wrócić na start).
def knightsToursMatch(n: Int, start: (Int, Int), closed: Boolean = false): LazyList[List[(Int, Int)]] = {
  def degree(p: (Int, Int), path: List[(Int, Int)]): Int = jumpsMatch(n, p).count(q => !path.contains(q))
  def canReturn(path: List[(Int, Int)]): Boolean = {
    (closed, path) match {
      case (false, _)                       => true
      case (true, p) if (p.length == n * n) => jumpsMatch(n, start).contains(p.head)
      case (true, p)                        => jumpsMatch(n, start).exists(q => !p.contains(q))
    }
  }
  def tours(path: List[(Int, Int)]): LazyList[List[(Int, Int)]] = {
    path match {
      case full if (full.length == n * n) => LazyList(full.reverse)
      case pos :: _ =>
        LazyList
          .from(jumpsMatch(n, pos).filterNot(path.contains).sortBy(degree(_, path)))
          .map(_ :: path)
          .filter(canReturn)
          .flatMap(tours)
      case Nil => LazyList.empty
    }
  }
  tours(List(start))
}

def closedToursMatch(n: Int, start: (Int, Int)): LazyList[List[(Int, Int)]] = {
  knightsToursMatch(n, start, closed = true)
}

// 4. Kolekcje (leniwa lista tras bez rekurencji: LazyList.iterate na stosie przeszukiwania w głąb)
def jumpsColl(n: Int, pos: (Int, Int)): List[(Int, Int)] = {
  knightMoves
    .map((dx, dy) => (pos._1 + dx, pos._2 + dy))
    .filter((x, y) => x >= 1 && x <= n && y >= 1 && y <= n)
}

// closed = true: szukamy tylko tras zamkniętych (odcięcie jak w wariancie 3)
def knightsToursColl(n: Int, start: (Int, Int), closed: Boolean = false): LazyList[List[(Int, Int)]] = {
  def canReturn(path: List[(Int, Int)]): Boolean = {
    !closed ||
    (if (path.length == n * n) jumpsColl(n, start).contains(path.head)
     else jumpsColl(n, start).exists(q => !path.contains(q)))
  }
  def next(path: List[(Int, Int)]): List[List[(Int, Int)]] = {
    jumpsColl(n, path.head)
      .filterNot(path.contains)
      .sortBy(p => jumpsColl(n, p).count(q => !path.contains(q)))
      .map(_ :: path)
      .filter(canReturn)
  }
  LazyList
    .iterate(List(List(start)))(stack =>
      stack match {
        case path :: rest if path.length == n * n => rest
        case path :: rest                         => next(path).foldRight(rest)(_ :: _)
        case Nil                                  => Nil
      }
    )
    .takeWhile(_.nonEmpty)
    .collect { case path :: _ if path.length == n * n => path.reverse }
}

def closedToursColl(n: Int, start: (Int, Int)): LazyList[List[(Int, Int)]] = {
  knightsToursColl(n, start, closed = true)
}

@main def p91(): Unit = {
  println(s"jumps(8, (1, 1)) = ${jumpsColl(8, (1, 1))}")
  println("Trasa skoczka na szachownicy 8x8 z pola (1, 1):")
  println(s"rekurencja:         ${knightsTourRec(8, (1, 1))}")
  println(s"rekurencja ogonowa: ${knightsTourTailRec(8, (1, 1))}")
  println(s"dopasowanie wzorca: ${knightsToursMatch(8, (1, 1)).headOption}")
  println(s"kolekcje:           ${knightsToursColl(8, (1, 1)).headOption}")
  println("Trzy pierwsze trasy (5x5) z leniwej listy:")
  println(knightsToursColl(5, (1, 1)).take(3).mkString("\n"))
  println("Trasa zamknięta (8x8) z pola (1, 1):")
  println(s"dopasowanie wzorca: ${closedToursMatch(8, (1, 1)).headOption}")
  println(s"kolekcje:           ${closedToursColl(8, (1, 1)).headOption}")
  println("Trasa zamknięta (6x6) z pola (1, 1):")
  println(s"dopasowanie wzorca: ${closedToursMatch(6, (1, 1)).headOption}")
  println(s"kolekcje:           ${closedToursColl(6, (1, 1)).headOption}")
}
