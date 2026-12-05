import scala.collection.mutable

object Day5 extends SinglePuzzle[Int, Int] {
  // [*7] [*5] [bksp] [1->9] [0->2] [9] [7] [oct] [/2]
  val buttons: List[Int => Int] = List(
    x => x * 7,                              // [*7]
    x => x * 5,                              // [*5]
    x => x / 10,                             // [bksp]
    x => x.toString.replace('1', '9').toInt, // [1->9]
    x => x.toString.replace('0', '2').toInt, // [0->2]
    x => x * 10 + 9,                         // [9]
    x => x * 10 + 7,                         // [7]
    x => Integer.toOctalString(x).toInt,     // [oct]
    x => x / 2                               // [/2]
  )

  // a press whose result overflows the display is ignored
  val cappedButtons: List[Int => Int] = buttons.map { f =>(x: Int) =>
    { val res = f(x); if (res > 9999) x else res }
  }

  override def part1(input: String): Int =
    Iterator
      .iterate(Set(0))(_.flatMap(x => buttons.map(_(x))))
      .take(4)
      .reduce(_ ++ _)
      .sum

  override def part2(input: String): Int = {
    val visited = mutable.Set[Int](0)
    val queue   = mutable.Queue[Int](0)
    while (!queue.isEmpty) {
      val cur = queue.dequeue()
      cappedButtons.foreach { f =>
        val next = f(cur)
        if (visited.add(next)) {
          queue.enqueue(next)
        }
      }
    }
    visited.sum
  }
}
