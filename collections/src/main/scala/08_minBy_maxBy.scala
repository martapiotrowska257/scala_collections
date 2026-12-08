/**
  * METODY: minBy(f: A => B) oraz maxBy(f: A => B)
  * -------------------------------------------------------------------------
  * - Na czym operują: Na niepustej sekwencji Seq[A].
  * - Co przyjmują: Funkcję f wyciągającą wartość porównywalną (np. cenę, wiek).
  * - Co zwracają: POJEDYNCZY ELEMENT typu A (cały obiekt/krotkę!), który ma
  *   najmniejszą / największą wartość klucza — NIE sam klucz i NIE kolekcję!
  *
  * Pułapka na kolokwium:
  * - Dla pustej sekwencji Seq.empty obie metody rzucają wyjątek!
  *   Dlatego zawsze najpierw obsługujemy `case Seq() => None` (albo używamy
  *   wbudowanych bezpiecznych odpowiedników: minByOption / maxByOption).
  */

@main
def demoMinByMaxBy(): Unit = {
  val players = Seq(("Tomek", 120), ("Ola", 350), ("Marek", 90), ("Kasia", 280))

  // Zwraca całą krotkę (String, Int), a nie tylko liczbę punktów!
  val winner = players.maxBy((name, pts) => pts)
  val last   = players.minBy((name, pts) => pts)

  println(s"Zwycięzca: ${winner._1} (${winner._2} pkt)") // Ola (350 pkt)
  println(s"Ostatni: ${last._1} (${last._2} pkt)")       // Marek (90 pkt)

  // Bezpieczna obsługa pustej listy za pomocą pattern matchingu:
  val emptyList = Seq.empty[(String, Int)]
  val safeWinner: Option[String] = emptyList match {
    case Seq() => None
    case _     => Some(emptyList.maxBy(_._2)._1)
  }
  println(s"Wynik dla pustej listy: $safeWinner") // None
}
