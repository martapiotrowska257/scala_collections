/**
  * KONSTRUKCJA: Wyliczenie for / yield (for-comprehension)
  * -------------------------------------------------------------------------
  * - Na czym operuje: Na generatorach (np. zakresach (1 to n).toList, sekwencjach, Option).
  * - Co zwraca: Nową kolekcję tego samego typu, co pierwszy generator (np. List),
  *   zawierającą wyniki z bloku yield dla kombinacji spełniających warunki if.
  *
  * Jak to działa pod maską:
  * - To nie jest pętla imperatywna! Kompilator Scali tłumaczy for / yield na
  *   zagnieżdżone wywołania flatMap, map oraz withFilter.
  * - Wewnątrz bloku for możesz podawać kolejne generatory (<-) oraz strażniki (if).
  * - Cały blok (for ... yield ...) jest wyrażeniem, więc możesz od razu wywołać
  *   na nim .toSet lub .toList.
  */

@main
def demoForYield(): Unit = {
  val sizes  = Seq("S", "M", "L")
  val colors = Seq("czarny", "biały")

  // 1. Generowanie wszystkich kombinacji rozmiar + kolor
  val tshirts = for {
    size  <- sizes
    color <- colors
  } yield s"Koszulka $size ($color)"
  println(s"Dostępne warianty: $tshirts")

  // 2. Generowanie z warunkiem (strażnikiem if): pary liczb od 1 do 4, których suma to 5
  val pairsSumToFive = (for {
    a <- (1 to 4).toList
    b <- (1 to 4).toList
    if a < b && a + b == 5
  } yield (a, b)).toSet
  println(s"Pary dające 5: $pairsSumToFive") // Set((1,4), (2,3))
}
