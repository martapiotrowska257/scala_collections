@main
def zad2(): Unit = {
 val dane = io.Source
  .fromResource("dane.txt")
  .getLines().toList

 // każdy wiersz zamieniamy na listę liczb
 val wiersze = dane
  .filter(linia => linia.trim != "")
  .map(linia => linia.split(" ").toList.filter(x => x != "").map(x => x.toInt))

 // ostatnia liczba w wierszu to mandaty, reszta to głosy na komitety
 val n = wiersze.head.length - 1

 // nazwy komitetów: A, B, C, ... (po Z: K27, K28, ...)
 val nazwy = (0 until n).toList.map(i =>
  if (i < 26) ('A' + i).toChar.toString else "K" + (i + 1)
 )

 // dla każdego okręgu liczymy, ile mandatów dostał każdy komitet
 val wynikiOkregow = wiersze.map(wiersz => {
  val glosy = wiersz.take(n)
  val mandaty = wiersz.last
  (1 to mandaty).foldLeft(List.fill(n)(0))((s, krok) => {
   val wsp = (0 until n).toList.map(i => glosy(i).toDouble / (s(i) + 1))
   val kto = wsp.indexOf(wsp.max)
   s.updated(kto, s(kto) + 1)
  })
 })

 // sumujemy mandaty każdego komitetu ze wszystkich okręgów
 val suma = (0 until n).toList.map(i => wynikiOkregow.map(w => w(i)).sum)

 println(nazwy.zip(suma))
}
