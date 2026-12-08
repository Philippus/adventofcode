package adventofcode2026

import scala.annotation.tailrec
import scala.io.Source
import scala.util.Using

object Day08:
  def generatePassword(seed: String, start: Int, length: Int) =
    @tailrec
    def loop(current: String, step: Int): String =
      if current.length >= start + length then
        current.substring(start - 1).take(length)
      else
        val addString = current.substring(step - 1, step + step - 1).reverse
        loop(current ++ addString, step + 1)

    loop(seed, 1)

  def parse(lines: Seq[String]): (String, Int, Int) =
    (
      lines.head.split(' ').last,
      lines.tail.head.split(' ').last.toInt,
      lines.last.split(' ').last.toInt
    )

  def importLines(): Seq[String] =
    Using.resource(Source.fromResource("2026/day08input.txt")): source =>
      source.getLines().toSeq
end Day08
