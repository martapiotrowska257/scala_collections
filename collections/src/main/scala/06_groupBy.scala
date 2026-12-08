/**
  * METODA: groupBy(f: A => K)
  * -------------------------------------------------------------------------
  * - Na czym operuje: Na sekwencji Seq[A].
  * - Co przyjmuje: Funkcję wyliczającą klucz grupowania K dla każdego elementu.
  * - Co zwraca: Map[K, Seq[A]] — słownik, gdzie kluczem jest wynik f, a wartością
  *   sekwencja wszystkich elementów, które dały ten sam klucz.
  *
  * Pułapka na kolokwium:
  * - Wynikiem jest Mapa (Map), a nie Set ani List! Wywołanie .map na Mapie daje dostęp
  *   do par (klucz, wartość), a na końcu trzeba użyć .toSet / .toList, jeśli wymaga tego typ.
  */

@main
def demoGroupBy(): Unit = {
  val words = Seq("kot", "pies", "dom", "okno", "las", "rower")

  // 1. Grupowanie słów według ich długości (kluczem jest Int, wartością Seq[String])
  val byLength: Map[Int, Seq[String]] = words.groupBy(word => word.length)
  println(s"Pogrupowane po długości: $byLength")
  // Map(3 -> Seq(kot, dom, las), 4 -> Seq(pies, okno), 5 -> Seq(rower))

  // 2. Przekształcenie Mapy w Set par (długość, liczba_słów)
  val counts: Set[(Int, Int)] = byLength
    .map((len, list) => (len, list.length))
    .toSet
  println(s"Ile słów danej długości: $counts") // Set((3,3), (4,2), (5,1))
}
