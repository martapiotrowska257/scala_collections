/**
  * METODY: drop(n) oraz take(n)
  * -------------------------------------------------------------------------
  * - Na czym operują: Na dowolnej sekwencji Seq[A] (List, Vector, Range itp.).
  * - Co przyjmują: Liczbę całkowitą n: Int (liczbę elementów do odrzucenia / pobrania).
  * - Co zwracają: Nową sekwencję tego samego typu Seq[A].
  *
  * Jak to działa w praktyce:
  * - seq.drop(n) -> odrzuca pierwsze n elementów od lewej i zwraca resztę.
  * - seq.take(n) -> bierze pierwsze n elementów od lewej, resztę odrzuca.
  *
  * Pułapka na kolokwium:
  * - Obie metody są bezpieczne dla wyjścia poza zakres! Jeśli n > seq.length,
  *   drop zwróci pustą sekwencję, a take całą sekwencję (bez IndexOutOfBoundsException).
  */

@main
def demoDropTake(): Unit = {
  val ranking = Seq("Ania", "Bartek", "Celina", "Dawid", "Ewa", "Filip")

  // 1. Podium — bierzemy pierwsze 3 osoby
  val podium = ranking.take(3)
  println(s"Podium: $podium") // Seq(Ania, Bartek, Celina)

  // 2. Poza podium — odrzucamy pierwsze 3 osoby
  val rest = ranking.drop(3)
  println(s"Poza podium: $rest") // Seq(Dawid, Ewa, Filip)

  // 3. Łączenie obu metod: bierzemy miejsca 3. i 4. (odrzucamy 2 pierwsze, bierzemy 2 kolejne)
  val middle = ranking.drop(2).take(2)
  println(s"Miejsca 3-4: $middle") // Seq(Celina, Dawid)
}
