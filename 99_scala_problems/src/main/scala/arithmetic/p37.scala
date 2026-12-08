// Calculate Euler’s totient function ϕ(m) (improved).
// See problem P34 for the definition of Euler’s totient function. If the list of the prime factors of a number m is known in the form of problem P36 then the function ϕ(m) can be efficiently calculated as follows: Let [[p_1, m_1], [p_2, m_2], [p_3, m_3], ...] be the list of prime factors (and their multiplicities) of a given number m. Then ϕ(m) can be calculated with the following formula: ϕ(m)=(p_1 - 1) * p_1^(m_1 - 1) * (p_2 - 1) * p_2^(m_2 - 1) * (p_3 - 1) * p_3^(m_3 - 1) * ... 
// Note that a^b stands for the bth power of a.
//
// Uwaga: zamiast metody na Int (np. 7.isPrime), która wymagałaby klasy z niejawną konwersją,
// rozwiązania są zwykłymi funkcjami (np. isPrime(7)).
// Każdy wariant korzysta z odpowiadającego mu wariantu funkcji primeFactorMultiplicity z P36.

import scala.annotation.tailrec

// 1. Rekurencja
def totientImprovedRec(m: Int): Int = {
  def power(b: Int, e: Int): Int = {
    if (e <= 0) 1
    else b * power(b, e - 1)
  }
  def helper(factors: List[(Int, Int)]): Int = {
    if (factors.isEmpty) 1
    else {
      val (p, k) = factors.head
      (p - 1) * power(p, k - 1) * helper(factors.tail)
    }
  }
  helper(primeFactorMultiplicityRec(m))
}

// 2. Rekurencja ogonowa
def totientImprovedTailRec(m: Int): Int = {
  @tailrec
  def power(b: Int, e: Int, acc: Int): Int = {
    e match {
      case e if (e <= 0) => acc
      case e             => power(b, e - 1, acc * b)
    }
  }
  @tailrec
  def helper(factors: List[(Int, Int)], acc: Int): Int = {
    factors match {
      case Nil            => acc
      case (p, k) :: rest => helper(rest, acc * (p - 1) * power(p, k - 1, 1))
    }
  }
  helper(primeFactorMultiplicityTailRec(m), 1)
}

// 3. Dopasowanie wzorca
def totientImprovedMatch(m: Int): Int = {
  def power(b: Int, e: Int): Int = {
    e match {
      case e if (e <= 0) => 1
      case e             => b * power(b, e - 1)
    }
  }
  def helper(factors: List[(Int, Int)]): Int = {
    factors match {
      case Nil            => 1
      case (p, k) :: rest => (p - 1) * power(p, k - 1) * helper(rest)
    }
  }
  helper(primeFactorMultiplicityMatch(m))
}

// 4. Kolekcje
def totientImprovedColl(m: Int): Int = {
  primeFactorMultiplicityColl(m).toList
    .map((p, k) => (p - 1) * List.fill(k - 1)(p).product)
    .product
}

@main def p37(): Unit = {
  println("ϕ(10) i ϕ(315)")
  println(s"rekurencja:         ${totientImprovedRec(10)}, ${totientImprovedRec(315)}")
  println(s"rekurencja ogonowa: ${totientImprovedTailRec(10)}, ${totientImprovedTailRec(315)}")
  println(s"dopasowanie wzorca: ${totientImprovedMatch(10)}, ${totientImprovedMatch(315)}")
  println(s"kolekcje:           ${totientImprovedColl(10)}, ${totientImprovedColl(315)}")
}
