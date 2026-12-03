package adventofcode2026

import adventofcode2026.Day03.*
import munit.FunSuite

import scala.io.Source
import scala.util.Using

class Day03Suite extends FunSuite:

  test("counts squares for the sample"):
    val input = importSampleLines()
    assertEquals(countSquares(parse(input)), 2)

  test("counts squares for the input"):
    val input = importLines()
    assertEquals(countSquares(parse(input)), 384)

  test("counts rotated squares for the samples"):
    assertEquals(countRotatedSquares(parse(importSampleLines2())), 6)
    assertEquals(countRotatedSquares(parse(importSampleLines3())), 6)

  test("counts rotated squares for the input"):
    val input = importLines()
    assertEquals(countRotatedSquares(parse(input)), 1785)

  def importSampleLines(): String =
    Using.resource(Source.fromResource("2026/day03sampleinput.txt")): source =>
      source.mkString

  def importSampleLines2(): String =
    Using.resource(Source.fromResource("2026/day03sampleinput2.txt")): source =>
      source.mkString

  def importSampleLines3(): String =
    Using.resource(Source.fromResource("2026/day03sampleinput3.txt")): source =>
      source.mkString
end Day03Suite
