package uk.co.danielrendall.adventofcode.y2025

import uk.co.danielrendall.adventofcode.utils.StreamUtils.*
import uk.co.danielrendall.adventofcode.utils.StringUtils.*

import scala.util.matching.Regex

object Day2 {

  val testData: LazyList[String] =
    """11-22,95-115,998-1012,1188511880-1188511890,222220-222224,
      |1698522-1698528,446443-446449,38593856-38593862,565653-565659,
      |824824821-824824827,2121212118-2121212124""".stripMargin.splitAndTrimToList.flatMap(_.split(','))

  val numbers: LazyList[String] = this.getClass.getResourceAsStream("/2025/day1.txt").lines.flatMap(_.split(','))

  private val RangeRegex: Regex = "^([0-9]+)-([0-9]+)$".r

  @main def d2p1(): Unit = {
    def solve(list: LazyList[String]): Unit = list.collect {
      case RangeRegex(start, end) =>
        p1FindInvalid(start, end)
    }
    solve(testData)
  }

  def p1FindInvalid(start: String, end: String): Unit = {
    println(start + " - " + end)
  }
}

