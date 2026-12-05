package adventofcode2026

import adventofcode2026.Day04.*
import munit.FunSuite

import scala.io.Source
import scala.util.Using

class Day04Suite extends FunSuite:

  test("finds minimum instructions needed for the samples"):
    assertEquals(miminumInstructionsNeeded("rgbrgbrgbr"), 3)
    assertEquals(miminumInstructionsNeeded("?rv"), 2)
    assertEquals(miminumInstructionsNeeded("o??v???y"), 5)
    assertEquals(miminumInstructionsNeeded("??bg?v??"), 4)
    assertEquals(miminumInstructionsNeeded("??b?????"), 1)
    assertEquals(miminumInstructionsNeeded("???"), 1)

  test("sums minimum instructions needed for the sample"):
    val lines = importSampleLines()
    assertEquals(sumOfMinimumInstructionsNeeded(lines), 16)

  test("sums minimum instructions needed for the input"):
    val lines = importLines()
    assertEquals(sumOfMinimumInstructionsNeeded(lines), 7971)

  test("finds minimum instructions needed for the giant barcode in the sample"):
    val lines = importSampleLines2()
    assertEquals(sumOfMinimumInstructionsNeededForGiantBarcode(lines), 16)

  test("finds minimum instructions needed for the giant barcode in the input"):
    val lines = importLines()
    assertEquals(sumOfMinimumInstructionsNeededForGiantBarcode(lines), 1655)

  def importSampleLines(): Seq[String] =
    Using.resource(Source.fromResource("2026/day04sampleinput.txt")): source =>
      source.getLines().toSeq

  def importSampleLines2(): Seq[String] =
    Using.resource(Source.fromResource("2026/day04sampleinput2.txt")): source =>
      source.getLines().toSeq
end Day04Suite
