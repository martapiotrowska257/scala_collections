/**
  * METODY: sortBy(f: A => B) oraz apply(idx: Int)
  * -------------------------------------------------------------------------
  * 1. sortBy(f):
  *    - Operuje na: Seq[A]
  *    - Zwraca: Nową sekwencję Seq[A] posortowaną rosnąco według wartości f(el).
  *    - Nie zmienia oryginalnej sekwencji!
  *
  * 2. apply(idx):
  *    - Operuje na: Seq[A]
  *    - Zwraca: Pojedynczy element typu A stojący pod indeksem idx (licząc od 0).
  *    - W Scali zapis seq(idx) to skrót od seq.apply(idx) (nie ma nawiasów kwadratowych!).
  *    - Uwaga: Rzuca IndexOutOfBoundsException, jeśli indeks nie istnieje.
  */

@main
def demoSortByApply(): Unit = {
  val products = Seq(("Chleb", 4.50), ("Masło", 8.99), ("Mleko", 3.20), ("Ser", 12.00))

  // 1. sortBy: sortujemy produkty rosnąco po cenie (drugi element krotki -> _._2)
  val sortedByPrice = products.sortBy((name, price) => price)
  println(s"Od najtańszego: $sortedByPrice")
  // Seq((Mleko,3.2), (Chleb,4.5), (Masło,8.99), (Ser,12.0))

  // 2. apply: wyciągamy drugi najtańszy produkt (indeks 1)
  val secondCheapest = sortedByPrice.apply(1) // to samo co sortedByPrice(1)
  println(s"Drugi najtańszy: ${secondCheapest._1} za ${secondCheapest._2} zł")
}
