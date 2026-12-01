package adventofcode2026

import adventofcode2026.Day01.*
import munit.FunSuite

import scala.io.Source
import scala.util.Using

class Day01Suite extends FunSuite:
  test("finds three most common id's for the sample"):
    val values = importSampleLines()
    assertEquals(186276L, threeMostCommonIds(values))

  test("finds three most common id's for the input"):
    val values = importLines()
    assertEquals(33712536L, threeMostCommonIds(values))

  test("finds three least common id's for the sample"):
    val values = importSampleLines()
    assertEquals(193050L, threeLeastCommonIds(values))

  test("finds three least common id's for the input"):
    val values = importLines()
    assertEquals(39373224L, threeLeastCommonIds(values))

  def importSampleLines(): Seq[Long] =
    Using.resource(Source.fromResource("2026/day01sampleinput.txt")): source =>
      source.getLines().map(_.toLong).toSeq
end Day01Suite
