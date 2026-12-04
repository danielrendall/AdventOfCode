package uk.co.danielrendall.adventofcode.y2022

import scala.util.matching.Regex
import uk.co.danielrendall.adventofcode.model.Span
import uk.co.danielrendall.adventofcode.utils.StreamUtils.*
import uk.co.danielrendall.adventofcode.utils.StringUtils.*

object Day4 {

  private val RangePair: Regex = "(?<g1>[0-9]+)-(?<g2>[0-9]+),(?<g3>[0-9]+)-(?<g4>[0-9]+)".r

  private val testData: LazyList[Pair[Span[Int]]] =
    """2-4,6-8
      |2-3,4-5
      |5-7,7-9
      |2-8,3-7
      |6-6,4-6
      |2-6,4-8""".stripMargin.splitAndTrimToList.map {
      case RangePair(g1, g2, g3, g4) => Pair(Span(g1.toInt, g2.toInt), Span(g3.toInt, g4.toInt))
    }

  private val games: LazyList[Pair[Span[Int]]] = this.getClass.getResourceAsStream("/2022/day4.txt").lines.filterNot(_.isEmpty).map {
    case RangePair(g1, g2, g3, g4) => Pair(Span(g1.toInt, g2.toInt), Span(g3.toInt, g4.toInt))
  }

  @main def d4p1(): Unit =
    def solve(list: LazyList[Pair[Span[Int]]]) =
      list.count(r => r.first.otherIsCompletelyIncluded(r.second) || r.second.otherIsCompletelyIncluded(r.first))

    println("Test: " + solve(testData))
    println("Actual: " + solve(games))

  @main def d4p2(): Unit =
    def solve(list: LazyList[Pair[Span[Int]]]) =
      list.count(r => !(r.first.end < r.second.start || r.first.start > r.second.end))

    println("Test: " + solve(testData))
    println("Actual: " + solve(games))

  private case class Pair[T](first: T, second: T)
}
