// Determine whether two positive integer numbers are coprime.
// Two numbers are coprime if their greatest common divisor equals 1.
// scala> 35.isCoprimeTo(64)
// res0: Boolean = true
//
// Uwaga: zamiast metody na Int (np. 7.isPrime), która wymagałaby klasy z niejawną konwersją,
// rozwiązania są zwykłymi funkcjami (np. isPrime(7)).
// Każdy wariant korzysta z odpowiadającego mu wariantu funkcji gcd z P32.

// 1. Rekurencja
def isCoprimeRec(a: Int, b: Int): Boolean = gcdRec(a, b) == 1

// 2. Rekurencja ogonowa
def isCoprimeTailRec(a: Int, b: Int): Boolean = gcdTailRec(a, b) == 1

// 3. Dopasowanie wzorca
def isCoprimeMatch(a: Int, b: Int): Boolean = {
  gcdMatch(a, b) match {
    case 1 => true
    case _ => false
  }
}

// 4. Kolekcje (gcd liczone przez Iterator.iterate z P32)
def isCoprimeColl(a: Int, b: Int): Boolean = gcdColl(a, b) == 1

@main def p33(): Unit = {
  println("35 i 64 względnie pierwsze?")
  println(s"rekurencja:         ${isCoprimeRec(35, 64)}")
  println(s"rekurencja ogonowa: ${isCoprimeTailRec(35, 64)}")
  println(s"dopasowanie wzorca: ${isCoprimeMatch(35, 64)}")
  println(s"kolekcje:           ${isCoprimeColl(35, 64)}")
}
