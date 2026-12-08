/**
  * METODY: zipWithIndex, filter, map
  * -------------------------------------------------------------------------
  * 1. zipWithIndex:
  *    - Operuje na: Seq[A]
  *    - Zwraca: Seq[(A, Int)] — paruje każdy element z jego indeksem (licząc od 0).
  *
  * 2. filter(predykat: A => Boolean):
  *    - Operuje na: Seq[A]
  *    - Zwraca: Seq[A] — zostawia TYLKO elementy, dla których predykat zwrócił true.
  *
  * 3. map(f: A => B):
  *    - Operuje na: Seq[A]
  *    - Zwraca: Seq[B] — przekształca każdy element 1-do-1 przy użyciu funkcji f.
  *
  * Wskazówka do Scali 3:
  * - Dzięki parameter untupling w Scali 3 możesz pisać .filter((el, idx) => ...)
  *   bez używania case (el, idx) => ...
  */

@main
def demoZipWithIndexFilterMap(): Unit = {
  val tasks = Seq("Kupić mleko", "Nauczyć się Scali", "Zrobić pranie", "Wysłać projekt")

  // 1. zipWithIndex: dodajemy indeksy do elementów
  val indexed = tasks.zipWithIndex
  println(s"Z indeksami: $indexed")
  // Seq((Kupić mleko,0), (Nauczyć się Scali,1), (Zrobić pranie,2), (Wysłać projekt,3))

  // 2. filter: zostawiamy tylko zadania stojące na parzystych indeksach (0, 2, ...)
  val evenTasks = indexed.filter((task, idx) => idx % 2 == 0)
  println(s"Parzyste indeksy: $evenTasks")

  // 3. map: formatujemy krotki w czytelne napisy (numerujemy od 1 dla człowieka)
  val formatted = evenTasks.map((task, idx) => s"${idx + 1}. $task")
  println(s"Sformatowane: $formatted") // Seq(1. Kupić mleko, 3. Zrobić pranie)
}
