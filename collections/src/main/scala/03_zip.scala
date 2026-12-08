/**
  * METODA: zip
  * -------------------------------------------------------------------------
  * - Na czym operuje: Na dwóch sekwencjach: seq1: Seq[A] oraz seq2: Seq[B].
  * - Co zwraca: Seq[(A, B)] — sekwencję krotek łączących elementy stojące na tych samych indeksach.
  *
  * Pułapka na kolokwium:
  * - Jeśli sekwencje mają RÓŻNĄ długość, zip przycina wynik do długości KRÓTSZEJ sekwencji!
  *   Nadmiarowe elementy z dłuższej kolekcji są po cichu ignorowane.
  *   (Gdybyś potrzebowała zachować wszystkie elementy, użyj zipAll).
  */

@main
def demoZip(): Unit = {
  val students = Seq("Ania", "Kacper", "Zosia", "Michał")
  val grades   = Seq(5.0, 3.5, 4.5) // celowo krótsza lista (brak oceny dla Michała)

  // Łączymy studentów z ich ocenami w pary (String, Double)
  val results = students.zip(grades)
  println(s"Wyniki: $results") // Seq((Ania,5.0), (Kacper,3.5), (Zosia,4.5)) — Michał został ucięty!

  // Przykład z filtrowaniem par: kto dostał powyżej 4.0?
  val topStudents = results
    .filter((name, grade) => grade > 4.0)
    .map((name, grade) => name)
  println(s"Najlepsi: $topStudents") // Seq(Ania, Zosia)
}
