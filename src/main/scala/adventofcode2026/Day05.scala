package adventofcode2026

import scala.io.Source
import scala.util.Using

object Day05:
  sealed trait Button:
    def press(input: String): String

  case class ValueButton(value: Int) extends Button:
    def press(input: String): String =
      val newInput = if input == "0" then value.toString else input ++ value.toString
      if newInput.length > 4 then input else newInput

  case class MulButton(value: Int) extends Button:
    def press(input: String): String =
      val newInput = (input.toInt * value).toString
      if newInput.length > 4 then input else newInput

  case class DivButton(value: Int) extends Button:
    def press(input: String): String = (input.toInt / value).toString

  case class ReplaceButton(source: Int, target: Int) extends Button:
    def press(input: String): String =
      input.replace(source.toString, target.toString)

  case object OctButton extends Button:
    def press(input: String): String =
      val newInput = input.toInt.toOctalString
      if newInput.length > 4 then input else newInput

  case object BackspaceButton extends Button:
    def press(input: String): String =
      if input.length == 1 then "0"
      else input.init

  def sumOfReachableDisplayValues(
      initialDisplayValue: String,
      buttons: Seq[Button],
      maxButtonPresses: Option[Int]
  ): Int =
    var buttonPresses = 0
    var done          = false
    var displayValues = Seq(initialDisplayValue)
    while if (maxButtonPresses.isDefined) !done && buttonPresses < maxButtonPresses.get else !done do
      buttonPresses += 1
      val newDisplayValues =
        displayValues.flatMap(displayValue => buttons.map(button => button.press(displayValue))).distinct.diff(
          displayValues
        )
      if newDisplayValues.isEmpty then done = true
      else
        displayValues = displayValues ++ newDisplayValues
    displayValues.map(_.toInt).sum

  def parse(lines: Seq[String]): Seq[Button] =
    lines.map:
      case s"[$i->$j]"                        => ReplaceButton(i.toInt, j.toInt)
      case s"[*$i]"                           => MulButton(i.toInt)
      case s"[/$i]"                           => DivButton(i.toInt)
      case s"[$i]" if i.toIntOption.isDefined => ValueButton(i.toInt)
      case "[oct]"                            => OctButton
      case "[bksp]"                           => BackspaceButton

  def importLines(): Seq[String] =
    Using.resource(Source.fromResource("2026/day05input.txt")): source =>
      source.getLines().toSeq.head.split(" ").toSeq
end Day05
