package uk.co.danielrendall.adventofcode.y2026

import uk.co.danielrendall.adventofcode.utils.StreamUtils.*
import uk.co.danielrendall.adventofcode.utils.StringUtils.*

object Day1 {

  private val testData: LazyList[String] =
    """57
      |57
      |55
      |57
      |76
      |78
      |57
      |45
      |43
      |78
      |43
      |76
      |43
      |78
      |57
      |45
      |57
      |76
      |43
      |43
      |76""".stripMargin.splitAndTrimToList

  private val numbers: LazyList[String] = this.getClass.getResourceAsStream("/2026/day1.txt").lines

  @main def d1p1(): Unit = {
    def solve(list: LazyList[String]) = list.toList.map(_.toInt).groupBy(identity).toList.sortBy(_._2.length)(using Ordering.Int.reverse).take(3).map(_._1).product

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }

  @main def d1p2(): Unit = {
    def solve(list: LazyList[String]) = list.toList.map(_.toInt).groupBy(identity).toList.sortBy(_._2.length).take(3).map(_._1).product

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }
}

