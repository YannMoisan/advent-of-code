import com.yannmoisan.util.grid.{Grid1D, Pos}

import scala.util.Try

object Day3 extends MultiPuzzle[Int, Int] {

  override def part1(input: Iterator[String]): Int = {
    val grid = Grid1D(input)
    (for {
      x <- 0 until grid.dim.width
      y <- 0 until grid.dim.height
      s <- 1 until math.min(grid.dim.width - x, grid.dim.width - y)
    } yield {
      if (
        grid.apply(grid.dim.index(Pos(x, y))) == '#' &&
          grid.apply(grid.dim.index(Pos(x, y+s))) == '#' &&
          grid.apply(grid.dim.index(Pos(x+s, y))) == '#' &&
          grid.apply(grid.dim.index(Pos(x+s, y+s))) == '#') 1 else 0

    }).sum
  }

  override def part2(input: Iterator[String]): Int = {
    val grid = Grid1D(input)
    (for {
      x <- 0 until grid.dim.width
      y <- 0 until grid.dim.height
      s <- 1 until math.min(grid.dim.width - x, grid.dim.width - y)
      r <- 0 until s
    } yield {
      Try(if (
        grid.apply(grid.dim.index(Pos(x+r, y))) == '#' &&
          grid.apply(grid.dim.index(Pos(x, y+s-r))) == '#' &&
          grid.apply(grid.dim.index(Pos(x+s, y+r))) == '#' &&
          grid.apply(grid.dim.index(Pos(x+s-r, y+s))) == '#') 1 else 0).getOrElse(0)

    }).sum
  }
}
// 2061 (too low)