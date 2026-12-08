package adventofcode2026

import adventofcode2026.Day08.*
import munit.FunSuite

import scala.io.Source
import scala.util.Using

class Day08Suite extends FunSuite:
  test("generates password for the sample"):
    val lines                 = importSampleLines()
    val (seed, start, length) = parse(lines)
    assertEquals(generatePassword(seed, start, length), "dceacbed")

  test("generates password for the input"):
    val lines                 = importLines()
    val (seed, start, length) = parse(lines)
    assertEquals(generatePassword(seed, start, length), "rdmrwmhvrwbqhvrd")

  def importSampleLines(): Seq[String] =
    Using.resource(Source.fromResource("2026/day08sampleinput.txt")): source =>
      source.getLines().toSeq

end Day08Suite
