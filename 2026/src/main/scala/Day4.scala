object Day4 extends MultiPuzzle[Int, Int] {

  override def part1(input: Iterator[String]): Int = {
    input.map { s =>
      (1 until s.size).find( i => testN(s, i)).getOrElse(s.size)
    }.sum
  }

  def testN(s: String, n: Int) = {
    (0 until n).map( i => s.indices.filter(_ % n == i).map(s(_)).filter(_ != '?').distinct.size <= 1).reduce(_ && _)
  }

  override def part2(input: Iterator[String]): Int = {
    val input2= input.mkString
    (1 until input2.size).find(i => testN(input2, i)).getOrElse(input2.size)
  }
}

// [day=4] (t=16ms) 8122
// [day=4] (t=385063ms) 1902 = 6min