import scala.annotation.tailrec

def countSatisfied[A](set: Set[A], preds: Set[A => Boolean]): Set[(A, Int)] = {
  val predsList = preds.toList
  @tailrec
  def helper(curr: List[A], currP: List[A => Boolean], count: Int, acc: List[(A, Int)]): Set[(A, Int)] = {
    (curr, currP) match {
      case (Nil, _) => acc.toSet
      case (h :: t, Nil) => helper(t, predsList, 0, (h, count) :: acc)
      case (h :: _, hP :: tP) if (hP(h)) => helper(curr, tP, count + 1, acc)
      case (_, _ :: tP) => helper(curr, tP, count, acc)
    }
  }
  helper(set.toList, predsList, 0, Nil)
}


@main
def zad1(): Unit = {
  val set = Set(1,2,3,4,5,6)
  val pred1 = (a: Int) => a % 2 == 0
  val pred2 = (a: Int) => a > 3
  
  val preds = Set(pred1, pred2)
  println(countSatisfied(set, preds)) // Set((1,0), (2,1), (3,0), (4,2), (5,1), (6,2))
}
