package adventofcode2026

import adventofcode2026.Day05.*
import munit.FunSuite

import scala.io.Source
import scala.util.Using

class Day05Suite extends FunSuite:
  test("sums reachable display values with max 3 button presses for the sample"):
    val buttons = parse(importSampleLines())
    assertEquals(sumOfReachableDisplayValues("0", buttons, Some(3)), 4268)

  test("sums reachable display values with max 3 button presses for the input"):
    val buttons = parse(importLines())
    assertEquals(sumOfReachableDisplayValues("0", buttons, Some(3)), 14771)

  test("sums all reachable display values for the sample"):
    val buttons = parse(importSampleLines())
    assertEquals(sumOfReachableDisplayValues("0", buttons, None), 35332647)

  test("sums all reachable display values for the input"):
    val buttons = parse(importLines())
    assertEquals(sumOfReachableDisplayValues("0", buttons, None), 43203833)

  def importSampleLines(): Seq[String] =
    Using.resource(Source.fromResource("2026/day05sampleinput.txt")): source =>
      source.getLines().toSeq.head.split(" ").toSeq

end Day05Suite
