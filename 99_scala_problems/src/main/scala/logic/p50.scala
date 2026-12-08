// Huffman code.
// First of all, consult a good book on discrete mathematics or algorithms for a detailed description of Huffman codes!
// We suppose a set of symbols with their frequencies, given as a list of (S, F) Tuples.  E.g. (("a", 45), ("b", 13), ("c", 12), ("d", 16), ("e", 9), ("f", 5)). Our objective is to construct a list of (S, C) Tuples, where C is the Huffman code word for the symbol S.
// scala> huffman(List(("a", 45), ("b", 13), ("c", 12), ("d", 16), ("e", 9), ("f", 5)))
// res0: List[String, String] = List((a,0), (b,101), (c,100), (d,111), (e,1101), (f,1100))
//
// Zamiast klasy drzewa każdy węzeł reprezentujemy krotką (waga, lista (symbol, kod)).
// Algorytm: dopóki jest więcej niż jeden węzeł, zdejmujemy dwa o najmniejszej wadze,
// do kodów pierwszego dopisujemy z przodu "0", do kodów drugiego "1", scalamy je
// i wstawiamy z powrotem do listy uporządkowanej rosnąco po wadze (za węzłami o równej wadze).
// Wynik podajemy w kolejności symboli z wejścia.

import scala.annotation.tailrec

// 1. Rekurencja
def huffmanRec(freqs: List[(String, Int)]): List[(String, String)] = {
  def insert(node: (Int, List[(String, String)]), queue: List[(Int, List[(String, String)])]): List[(Int, List[(String, String)])] = {
    if (queue.isEmpty || node._1 < queue.head._1) node :: queue
    else queue.head :: insert(node, queue.tail)
  }
  def sort(nodes: List[(Int, List[(String, String)])]): List[(Int, List[(String, String)])] = {
    if (nodes.isEmpty) Nil
    else insert(nodes.head, sort(nodes.tail))
  }
  // dopisuje prefiks do kodów z listy codes, wynik dokleja na początek listy rest
  def prefixAll(prefix: String, codes: List[(String, String)], rest: List[(String, String)]): List[(String, String)] = {
    if (codes.isEmpty) rest
    else (codes.head._1, prefix + codes.head._2) :: prefixAll(prefix, codes.tail, rest)
  }
  def build(queue: List[(Int, List[(String, String)])]): List[(String, String)] = {
    if (queue.isEmpty) Nil
    else if (queue.tail.isEmpty) queue.head._2
    else {
      val (w1, c1) = queue.head
      val (w2, c2) = queue.tail.head
      val merged   = prefixAll("0", c1, prefixAll("1", c2, Nil))
      build(insert((w1 + w2, merged), queue.tail.tail))
    }
  }
  // wejście odwracamy, bo insert umieszcza element za równymi mu - sortowanie pozostaje stabilne
  val codes = build(sort(freqs.reverse.map((s, f) => (f, List((s, ""))))))
  def lookup(s: String, l: List[(String, String)]): String = {
    if (l.head._1 == s) l.head._2 else lookup(s, l.tail)
  }
  freqs.map((s, _) => (s, lookup(s, codes)))
}

// 2. Rekurencja ogonowa
def huffmanTailRec(freqs: List[(String, Int)]): List[(String, String)] = {
  type Node = (Int, List[(String, String)])

  @tailrec
  def prependAll(revFront: List[Node], acc: List[Node]): List[Node] = {
    revFront match {
      case Nil    => acc
      case h :: t => prependAll(t, h :: acc)
    }
  }
  // wstawia węzeł za wszystkimi węzłami o wadze <= jego wadze
  @tailrec
  def insert(node: Node, queue: List[Node], revFront: List[Node]): List[Node] = {
    (node, queue) match {
      case ((w, _), (qw, qc) :: t) if (qw <= w) => insert(node, t, (qw, qc) :: revFront)
      case _                                    => prependAll(revFront, node :: queue)
    }
  }
  // dopisuje prefiks do kodów, wynik dokłada (odwrócony) na początek out
  @tailrec
  def prefixOnto(codes: List[(String, String)], prefix: String, out: List[(String, String)]): List[(String, String)] = {
    codes match {
      case Nil         => out
      case (s, c) :: t => prefixOnto(t, prefix, (s, prefix + c) :: out)
    }
  }
  @tailrec
  def leaves(curr: List[(String, Int)], queue: List[Node]): List[Node] = {
    curr match {
      case Nil         => queue
      case (s, f) :: t => leaves(t, insert((f, (s, "") :: Nil), queue, Nil))
    }
  }
  @tailrec
  def build(queue: List[Node]): List[(String, String)] = {
    queue match {
      case Nil                         => Nil
      case (_, codes) :: Nil           => codes
      case (w1, c1) :: (w2, c2) :: rest =>
        build(insert((w1 + w2, prefixOnto(c2, "1", prefixOnto(c1, "0", Nil)).reverse), rest, Nil))
    }
  }
  @tailrec
  def lookup(s: String, codes: List[(String, String)]): String = {
    codes match {
      case Nil                      => ""
      case (cs, c) :: _ if (cs == s) => c
      case _ :: t                   => lookup(s, t)
    }
  }
  val codes = build(leaves(freqs, Nil))
  @tailrec
  def result(curr: List[(String, Int)], acc: List[(String, String)]): List[(String, String)] = {
    curr match {
      case Nil         => acc.reverse
      case (s, _) :: t => result(t, (s, lookup(s, codes)) :: acc)
    }
  }
  result(freqs, Nil)
}

// 3. Dopasowanie wzorca
def huffmanMatch(freqs: List[(String, Int)]): List[(String, String)] = {
  type Node = (Int, List[(String, String)])
  def insert(node: Node, queue: List[Node]): List[Node] = {
    (node, queue) match {
      case ((w, _), h :: t) if (h._1 <= w) => h :: insert(node, t)
      case _                               => node :: queue
    }
  }
  def leaves(curr: List[(String, Int)], queue: List[Node]): List[Node] = {
    curr match {
      case Nil         => queue
      case (s, f) :: t => leaves(t, insert((f, List((s, ""))), queue))
    }
  }
  // dopisuje prefiks do kodów z listy codes, wynik dokleja na początek listy rest
  def prefixAll(prefix: String, codes: List[(String, String)], rest: List[(String, String)]): List[(String, String)] = {
    codes match {
      case Nil         => rest
      case (s, c) :: t => (s, prefix + c) :: prefixAll(prefix, t, rest)
    }
  }
  def build(queue: List[Node]): List[(String, String)] = {
    queue match {
      case Nil               => Nil
      case (_, codes) :: Nil => codes
      case (w1, c1) :: (w2, c2) :: rest =>
        build(insert((w1 + w2, prefixAll("0", c1, prefixAll("1", c2, Nil))), rest))
    }
  }
  val codes = build(leaves(freqs, Nil))
  def lookup(s: String, l: List[(String, String)]): String = {
    l match {
      case Nil                       => ""
      case (cs, c) :: _ if (cs == s) => c
      case _ :: t                    => lookup(s, t)
    }
  }
  freqs.map((s, _) => (s, lookup(s, codes)))
}

// 4. Kolekcje
def huffmanColl(freqs: List[(String, Int)]): List[(String, String)] = {
  val start = freqs.map((s, f) => (f, List((s, "")))).sortBy(_._1)
  val codes = Iterator
    .iterate(start)(queue =>
      queue match {
        case (w1, c1) :: (w2, c2) :: rest =>
          val merged = c1.map((s, c) => (s, "0" + c)).foldRight(c2.map((s, c) => (s, "1" + c)))(_ :: _)
          // nowy węzeł wstawiamy za wszystkimi węzłami o wadze <= jego wadze
          val (lighter, heavier) = rest.span(_._1 <= w1 + w2)
          lighter.foldRight((w1 + w2, merged) :: heavier)(_ :: _)
        case _ => queue
      }
    )
    .dropWhile(_.length > 1)
    .next()
    .flatMap(_._2)
    .toMap
  freqs.map((s, _) => (s, codes(s)))
}

@main def p50(): Unit = {
  val freqs = List(("a", 45), ("b", 13), ("c", 12), ("d", 16), ("e", 9), ("f", 5))
  println(s"Częstości: $freqs")
  println(s"rekurencja:         ${huffmanRec(freqs)}")
  println(s"rekurencja ogonowa: ${huffmanTailRec(freqs)}")
  println(s"dopasowanie wzorca: ${huffmanMatch(freqs)}")
  println(s"kolekcje:           ${huffmanColl(freqs)}")
}
