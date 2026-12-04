object Day4 extends MultiPuzzle[Int, Int] {

  override def part1(input: Iterator[String]): Int = {
    input.map(smallestPeriod).sum
  }

  override def part2(input: Iterator[String]): Int = {
    smallestPeriod(input.mkString)
  }

  private def smallestPeriod(sequence: String): Int =
    (1 to sequence.length)
      .find(isValidPeriod(sequence, _))
      .getOrElse(sequence.length)

  /** True if `sequence` is consistent with a block of length `period` repeated, where `?` matches anything. */
  private def isValidPeriod(s: String, period: Int) : Boolean= {
    (0 until period).forall(i => (i until s.size by period).map(s(_)).filter(_ != '?').distinct.size <= 1)
  }

}
