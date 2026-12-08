/**
  * METODA: foldLeft (składanie od lewej do prawej)
  * -------------------------------------------------------------------------
  * - Sygnatura (uproszczona): seq.foldLeft(z: B)((acc: B, el: A) => B): B
  * - Na czym operuje: Na sekwencji Seq[A] oraz wartości początkowej akumulatora z: B.
  * - Co zwraca: Pojedynczą wartość typu B (może to być liczba, napis, albo nowa lista!).
  *
  * Jak to działa w praktyce:
  * - Przechodzi po elementach od lewej do prawej.
  * - W każdym kroku bierze dotychczasowy wynik (acc) oraz bieżący element (el),
  *   a to co zwróci ciało funkcji, staje się nowym akumulatorem w kolejnym kroku.
  *
  * Pułapka na kolokwium:
  * - Gdy akumulatorem jest Lista (List.empty[A]), doklejanie na początek (el :: acc)
  *   jest szybkie O(1), ale odwraca kolejność elementów. Trzeba użyć .reverse na końcu!
  */

@main
def demoFoldLeft(): Unit = {
  // Przykład 1: Akumulator liczbowy — obliczanie łącznego kosztu koszyka
  val prices = Seq(12.50, 4.00, 19.99, 3.51)
  val totalCost = prices.foldLeft(0.0)((acc, price) => acc + price)
  println(s"Suma zakupów: $totalCost zł") // 40.0 zł

  // Przykład 2: Akumulator jako napis — sklejanie słów w zdanie
  val words = Seq("Scala", "jest", "super")
  val sentence = words.foldLeft("")((acc, word) => if acc.isEmpty then word else s"$acc $word")
  println(s"Zdanie: $sentence") // "Scala jest super"

  // Przykład 3: Akumulator jako Lista — budowanie nowej listy (pamiętamy o .reverse!)
  val numbers = Seq(1, 2, 3, 4, 5)
  val doubledEvens = numbers.foldLeft(List.empty[Int])((acc, n) => {
    if n % 2 == 0 then (n * 10) :: acc
    else acc
  }).reverse
  println(s"Parzyste x10: $doubledEvens") // List(20, 40)
}
