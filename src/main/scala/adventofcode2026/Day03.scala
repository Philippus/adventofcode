package adventofcode2026

import scala.io.Source
import scala.util.Using

object Day03:
  def countSquares(grid: Array[Array[Char]]): Int =
    (for
      y      <- grid.indices
      x      <- grid(y).indices
      length <- 1.until(grid.length)
      if grid.isDefinedAt(y + length) && grid(y).isDefinedAt(x + length)
      if grid(y)(x) == '#' &&
        grid(y + length)(x) == '#' &&
        grid(y)(x + length) == '#' &&
        grid(y + length)(x + length) == '#'
    yield 1).sum

  def countRotatedSquares(grid: Array[Array[Char]]): Int =
    (for
      y       <- grid.indices
      x       <- grid(y).indices
      lengthY <- 1.until(grid.length)
      lengthX <- 1.until(grid.length)
      if grid.isDefinedAt(y + lengthY) && grid(y).isDefinedAt(x + lengthX)
      if grid.isDefinedAt(y + lengthY + lengthX) && grid(y).isDefinedAt(x + lengthX - lengthY)
      if grid.isDefinedAt(y + lengthX) && grid(y).isDefinedAt(x - lengthY)
      if grid(y)(x) == '#' &&
        grid(y + lengthY)(x + lengthX) == '#' &&
        grid(y + lengthY + lengthX)(x + lengthX - lengthY) == '#' &&
        grid(y + lengthX)(x - lengthY) == '#'
    yield 1).sum + countSquares(grid)

  def parse(input: String): Array[Array[Char]] =
    input.split('\n').map(_.toCharArray)

  def importLines(): String =
    Using.resource(Source.fromResource("2026/day03input.txt")): source =>
      source.mkString
end Day03
