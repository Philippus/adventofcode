package adventofcode2026

import scala.annotation.tailrec
import scala.collection.mutable
import scala.io.Source
import scala.util.Using

object Day10:
  extension (grid: Array[Array[Char]])
    def left(pos: (Int, Int)): (Int, Int) = (pos._1, pos._2 - 1)

    def up(pos: (Int, Int)): (Int, Int) = (pos._1 - 1, pos._2)

    def right(pos: (Int, Int)): (Int, Int) = (pos._1, pos._2 + 1)

    def down(pos: (Int, Int)): (Int, Int) = (pos._1 + 1, pos._2)

  def moveRobotToShelter(startPos: (Int, Int), grid: Array[Array[Char]]): Long =
    val visited: scala.collection.mutable.Map[(Int, Int), Long] = scala.collection.mutable.Map(startPos -> 0L)
    val queue: scala.collection.mutable.ListBuffer[(Int, Int)]  = scala.collection.mutable.ListBuffer(startPos)
    while queue.nonEmpty do
      val current    = queue.head
      val candidates = Seq(grid.left(current), grid.up(current), grid.right(current), grid.down(current)).filter:
        candidate =>
          (grid(candidate._1)(candidate._2) == '.' || grid(candidate._1)(candidate._2) == 'S') &&
            !visited.contains(candidate)
      candidates.foreach: candidate =>
        visited.update(candidate, visited(current) + 1L)
      queue.addAll(candidates)
      queue.remove(0)
    visited.filter(c => grid(c._1._1)(c._1._2) == 'S').toSeq.minBy(_._2)._2

  def robotStartingPoints(grid: Array[Array[Char]]) =
    (for
      y <- grid.indices
      x <- grid(y).indices
      if grid(y)(x) == '@'
    yield (y, x))

  def moveRobotsToShelters(regions: Seq[Array[Array[Char]]]): Long =
    regions.map: region =>
      robotStartingPoints(region).map: startPos =>
        moveRobotToShelter(startPos, region)
      .sum
    .product

  def drawGrid(grid: Array[Array[Char]]): String =
    grid.map(_.mkString).mkString("\n") :+ '\n'

  def parse(input: String): Array[Array[Char]] =
    input.split('\n').map(_.toCharArray)

  def importLines(): String =
    Using.resource(Source.fromResource("2026/day10input.txt")): source =>
      source.mkString
end Day10
