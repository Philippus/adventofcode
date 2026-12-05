package adventofcode2026

import scala.io.Source
import scala.util.Using

object Day04:
  def checkBarcodeForInstructionLength(barcode: String, instructionLength: Int): Boolean =
    val groups = barcode.grouped(instructionLength).toSeq
    val combos = groups.combinations(2)
    combos.forall: combo =>
      combo.head.zip(combo.last).forall: zippedChars =>
        zippedChars._1 == '?' || zippedChars._2 == '?' || zippedChars._1 == zippedChars._2

  def miminumInstructionsNeeded(barcode: String): Int =
    var i     = 0
    var found = false
    while !found do
      i += 1
      if checkBarcodeForInstructionLength(barcode, i) then
        found = true
    i

  def sumOfMinimumInstructionsNeeded(barcodes: Seq[String]): Int =
    barcodes.map(miminumInstructionsNeeded).sum

  def sumOfMinimumInstructionsNeededForGiantBarcode(barcodes: Seq[String]): Int =
    miminumInstructionsNeeded(barcodes.mkString.replace("\n", ""))

  def importLines(): Seq[String] =
    Using.resource(Source.fromResource("2026/day04input.txt")): source =>
      source.getLines().toSeq
end Day04
