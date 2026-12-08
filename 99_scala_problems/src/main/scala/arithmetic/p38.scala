// Compare the two methods of calculating Euler’s totient function.
// Use the solutions of problems P34 and P37 to compare the algorithms. Try to calculate ϕ(10090) as an example.
//
// Porównujemy dla każdego z czterech sposobów wersję z P34 (totient...) z wersją z P37 (totientImproved...).

// Mierzy czas obliczenia (w milisekundach) - zwraca parę (wynik, czas).
def measure[A](block: => A): (A, Double) = {
  val start  = System.nanoTime()
  val result = block
  (result, (System.nanoTime() - start) / 1e6)
}

def compareTotients(name: String, basic: Int => Int, improved: Int => Int, m: Int): String = {
  val (r1, t1) = measure(basic(m))
  val (r2, t2) = measure(improved(m))
  f"$name%-20s P34: ϕ($m) = $r1 ($t1%.3f ms)   P37: ϕ($m) = $r2 ($t2%.3f ms)"
}

@main def p38(): Unit = {
  val m = 10090
  val variants = List(
    ("rekurencja", totientRec, totientImprovedRec),
    ("rekurencja ogonowa", totientTailRec, totientImprovedTailRec),
    ("dopasowanie wzorca", totientMatch, totientImprovedMatch),
    ("kolekcje", totientColl, totientImprovedColl)
  )
  // pierwsze przejście "rozgrzewa" JVM, drugie daje wiarygodniejsze czasy
  variants.map((name, basic, improved) => compareTotients(name, basic, improved, m))
  println(variants.map((name, basic, improved) => compareTotients(name, basic, improved, m)).mkString("\n"))
}
