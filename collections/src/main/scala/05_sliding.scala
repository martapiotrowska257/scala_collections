/**
  * METODA: sliding(size, step)
  * -------------------------------------------------------------------------
  * - Na czym operuje: Na sekwencji Seq[A].
  * - Co przyjmuje: size (rozmiar okna) oraz opcjonalnie step (krok przesunięcia, domyślnie 1).
  * - Co zwraca: Iterator[Seq[A]] — leniwy iterator produkujący kolejne wycinki (okna).
  *
  * Jak to działa w praktyce:
  * - Dla Seq(10, 20, 30, 40).sliding(2, 1) generuje kolejno: Seq(10, 20), Seq(20, 30), Seq(30, 40).
  * - Iterator ma już metody .filter, .map, .isEmpty — nie trzeba zamieniać go na .toList!
  *
  * Pułapki na kolokwium:
  * 1. Jeśli wejściowa sekwencja ma 1 element (np. Seq(5)), sliding(2) zwróci 1-elementowe
  *    okno Seq(5). Dlatego w match case warto mieć bezpieczne `case _ => false`.
  * 2. Iterator jest jednorazowy — po pierwszym przejściu (np. println) jest pusty!
  */

@main
def demoSliding(): Unit = {
  val temps = Seq(18, 20, 25, 22, 26)

  // Podgląd wszystkich okien 2-elementowych (zamieniamy na toList tylko do wyświetlenia)
  val pairs = temps.sliding(2, 1).toList
  println(s"Pary kolejnych dni: $pairs")
  // List(Seq(18, 20), Seq(20, 25), Seq(25, 22), Seq(22, 26))

  // Sprawdzamy, ile razy temperatura wzrosła o co najmniej 4 stopnie z dnia na dzień
  val bigJumps = temps.sliding(2, 1).filter {
    case Seq(prev, next) if next - prev >= 4 => true
    case _                                   => false
  }.toList
  println(s"Duże skoki temperatury: $bigJumps") // List(Seq(20, 25), Seq(22, 26))
}
