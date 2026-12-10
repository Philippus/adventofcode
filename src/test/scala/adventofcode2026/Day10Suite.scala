package adventofcode2026

import adventofcode2026.Day10.*
import munit.FunSuite

import scala.io.Source
import scala.util.Using

class Day10Suite extends FunSuite:
  test("determines amount of instructions needed for the sample"):
    val regions = importSampleLines().split("\n\n").map(parse)
    assertEquals(moveRobotsToShelters(regions.toSeq), 48384L)

  test("determines amount of instructions needed for the input"):
    val regions = importLines().split("\n\n").map(parse)
    assertEquals(moveRobotsToShelters(regions.toSeq), 45237104640L)

  def importSampleLines(): String =
    Using.resource(Source.fromResource("2026/day10sampleinput.txt")): source =>
      source.mkString
end Day10Suite
