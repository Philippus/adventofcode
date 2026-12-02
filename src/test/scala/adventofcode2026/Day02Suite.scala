package adventofcode2026

import adventofcode2026.Day02.*
import munit.FunSuite

import scala.io.Source
import scala.util.Using

class Day02Suite extends FunSuite:
  test("calculates travel distance for the samples"):
    assertEquals(travel("obbvb", 0), 16)
    assertEquals(travel("roygbv", 0), 11)
    assertEquals(travel("vbgyor", 0), 30)
    assertEquals(travel("vvvvvv", 0), 35)

  test("calculates travel distance for the input"):
    val program = importLines()
    assertEquals(travel(program, 0), 3958)

  test("calculates furthest travel distance for the samples"):
    val input = importSampleLines()
    assertEquals(findFurthest("rybryb", 0), 32)
    assertEquals(findFurthest("vrvbvg", 0), 33)
    assertEquals(findFurthest("groovyyoyo", 0), 55)
    assertEquals(findFurthest("roygbvroygbvroygbv", 0), 103)

  test("calculates furthest travel distance for the input"):
    val input   = importSampleLines()
    val program = importLines()
    assertEquals(findFurthest(program, 0), 6511)

  def importSampleLines(): String =
    Using.resource(Source.fromResource("2026/day02sampleinput.txt")): source =>
      source.getLines().toSeq.head
end Day02Suite
