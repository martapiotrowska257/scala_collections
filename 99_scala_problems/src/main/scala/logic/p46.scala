// Truth tables for logical expressions.
// Define functions and, or, nand, nor, xor, impl, and equ (for logical equivalence) which return true or false according to the result of their respective operations; e.g. and(A, B) is true if and only if both A and B are true.
// scala> and(true, true)
// res0: Boolean = true
// scala> xor(true. true)
// res1: Boolean = false
// A logical expression in two variables can then be written as an function of two variables, e.g: (a: Boolean, b: Boolean) => and(or(a, b), nand(a, b))
// Now, write a function called table2 which prints the truth table of a given logical expression in two variables.
// scala> table2((a: Boolean, b: Boolean) => and(a, or(a, b)))
// A     B     result
// true  true  true
// true  false true
// false true  false
// false false false

import scala.annotation.tailrec

// Funkcje logiczne - zdefiniowane wyłącznie przez dopasowanie wzorca
// (bez wbudowanych operatorów &&, ||, !).
def not(a: Boolean): Boolean = {
  a match {
    case true  => false
    case false => true
  }
}

def and(a: Boolean, b: Boolean): Boolean = {
  (a, b) match {
    case (true, true) => true
    case _            => false
  }
}

def or(a: Boolean, b: Boolean): Boolean = {
  (a, b) match {
    case (false, false) => false
    case _              => true
  }
}

def nand(a: Boolean, b: Boolean): Boolean = not(and(a, b))

def nor(a: Boolean, b: Boolean): Boolean = not(or(a, b))

def xor(a: Boolean, b: Boolean): Boolean = {
  (a, b) match {
    case (true, false) | (false, true) => true
    case _                             => false
  }
}

def impl(a: Boolean, b: Boolean): Boolean = or(not(a), b)

def equ(a: Boolean, b: Boolean): Boolean = not(xor(a, b))

def row(a: Boolean, b: Boolean, f: (Boolean, Boolean) => Boolean): String = {
  f"$a%-5s $b%-5s ${f(a, b)}"
}

val header = "A     B     result"

// 1. Rekurencja (przechodzimy rekurencyjnie po wartościach A i B)
def table2Rec(f: (Boolean, Boolean) => Boolean): Unit = {
  val values = List(true, false)
  def rowsFor(a: Boolean, bs: List[Boolean]): Unit = {
    if (bs.nonEmpty) {
      println(row(a, bs.head, f))
      rowsFor(a, bs.tail)
    }
  }
  def rows(as: List[Boolean]): Unit = {
    if (as.nonEmpty) {
      rowsFor(as.head, values)
      rows(as.tail)
    }
  }
  println(header)
  rows(values)
}

// 2. Rekurencja ogonowa (wiersz k = 0..3: A = (k / 2 == 0), B = (k % 2 == 0))
def table2TailRec(f: (Boolean, Boolean) => Boolean): Unit = {
  @tailrec
  def helper(k: Int): Unit = {
    k match {
      case k if (k > 3) => ()
      case k =>
        println(row(k / 2 == 0, k % 2 == 0, f))
        helper(k + 1)
    }
  }
  println(header)
  helper(0)
}

// 3. Dopasowanie wzorca
def table2Match(f: (Boolean, Boolean) => Boolean): Unit = {
  def rows(pairs: List[(Boolean, Boolean)]): Unit = {
    pairs match {
      case Nil => ()
      case (a, b) :: t =>
        println(row(a, b, f))
        rows(t)
    }
  }
  println(header)
  rows(List((true, true), (true, false), (false, true), (false, false)))
}

// 4. Kolekcje
def table2Coll(f: (Boolean, Boolean) => Boolean): Unit = {
  val values = List(true, false)
  val rows   = values.flatMap(a => values.map(b => row(a, b, f)))
  println((header :: rows).mkString("\n"))
}

@main def p46(): Unit = {
  println(s"and(true, true) = ${and(true, true)}")
  println(s"xor(true, true) = ${xor(true, true)}")
  val expr = (a: Boolean, b: Boolean) => and(a, or(a, b))
  println("--- rekurencja ---")
  table2Rec(expr)
  println("--- rekurencja ogonowa ---")
  table2TailRec(expr)
  println("--- dopasowanie wzorca ---")
  table2Match(expr)
  println("--- kolekcje ---")
  table2Coll(expr)
  println("--- kolekcje: and(or(a, b), nand(a, b)) ---")
  table2Coll((a, b) => and(or(a, b), nand(a, b)))
}
