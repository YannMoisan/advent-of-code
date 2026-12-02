object Day1 extends MultiPuzzle[Int, Int] {
  override def part1(input: Iterator[String]): Int =
    input.map(_.toInt).toList.groupMapReduce(identity)(_ => 1)(_ + _).toList.sortBy(-_._2).map(_._1).take(3).product

  override def part2(input: Iterator[String]): Int = {
    input.map(_.toInt).toList.groupMapReduce(identity)(_ => 1)(_ + _).toList.sortBy(_._2).map(_._1).take(3).product
  }
}
