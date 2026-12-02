object Day2 extends SinglePuzzle[Int, Int] {
  val waypoints = LazyList.continually("roygbv").flatten

  override def part1(input: String): Int = {
    input.foldLeft(0) { case (pos, ch) => waypoints.indexOf(ch, pos+1) }
  }

  override def part2(input: String): Int = {
    val sorted = input.sortBy {
      case 'r' => 1
      case 'v' => 2
      case 'b' => 3
      case 'g' => 4
      case 'y' => 5
      case 'o' => 6
    }
    sorted.foldLeft(0) { case (pos, ch) => waypoints.indexOf(ch, pos+1) }
  }
}
