package adventofcode2026

import scala.annotation.tailrec
import scala.io.Source
import scala.util.Using

object Day02:
  val defaultWaypoints = "roygbv"

  @tailrec
  def travel(program: String, cursor: Int, currentWaypoints: String = defaultWaypoints): Int =
    if program.isEmpty then
      cursor
    else
      val head = program.head
      if currentWaypoints.indexOf(head, cursor + 1) == -1 then
        travel(
          program.tail,
          (currentWaypoints ++ defaultWaypoints).indexOf(head, cursor + 1),
          currentWaypoints ++ defaultWaypoints
        )
      else
        travel(program.tail, currentWaypoints.indexOf(head, cursor + 1), currentWaypoints)

  @tailrec
  def findFurthest(program: String, cursor: Int, currentWaypoints: String = defaultWaypoints): Int =
    if program.isEmpty then
      cursor
    else
      val instructions                                             = program.distinct
      val (furthestInstruction, furthestCursor, furthestWaypoints) = (instructions.map: instruction =>
        if currentWaypoints.indexOf(instruction, cursor + 1) == -1 then
          (
            instruction,
            (currentWaypoints ++ defaultWaypoints).indexOf(instruction, cursor + 1),
            currentWaypoints ++ defaultWaypoints
          )
        else
          (instruction, currentWaypoints.indexOf(instruction, cursor + 1), currentWaypoints)
      ).maxBy(_._2)
      findFurthest(program.replaceFirst(furthestInstruction.toString, ""), furthestCursor, furthestWaypoints)

  def importLines(): String =
    Using.resource(Source.fromResource("2026/day02input.txt")): source =>
      source.getLines().toSeq.head
end Day02
