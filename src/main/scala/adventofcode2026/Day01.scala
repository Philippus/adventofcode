package adventofcode2026

import scala.io.Source
import scala.util.Using

object Day01:
  def threeMostCommonIds(values: Seq[Long]): Long =
    values.groupBy(identity).toSeq.sortBy(_._2.length).takeRight(3).map(_._1).product

  def threeLeastCommonIds(values: Seq[Long]): Long =
    values.groupBy(identity).toSeq.sortBy(_._2.length).take(3).map(_._1).product

  def importLines(): Seq[Long] =
    Using.resource(Source.fromResource("2026/day01input.txt")): source =>
      source.getLines().map(_.toLong).toSeq
end Day01
