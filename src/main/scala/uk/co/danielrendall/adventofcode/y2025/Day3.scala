package uk.co.danielrendall.adventofcode.y2025

import scala.annotation.tailrec
import uk.co.danielrendall.adventofcode.utils.StreamUtils.*
import uk.co.danielrendall.adventofcode.utils.StringUtils.*

object Day3 {

  private val testData: LazyList[String] =
    """987654321111111
      |811111111111119
      |234234234234278
      |818181911112111""".stripMargin.splitAndTrimToList

  private val numbers: LazyList[String] = this.getClass.getResourceAsStream("/2025/day3.txt").lines

  @main def d3p1(): Unit = {
    def solve(list: LazyList[String]): Int = list.map { s =>
      val (idx, c1) = findMaxBetween(s, 0, s.length - 1)
      val (_, c2) = findMaxBetween(s, idx + 1, s.length)
      s"$c1$c2".toInt
    }.sum

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }

  @main def d3p2(): Unit = {
    def solve(list: LazyList[String]) = list.map { s =>
      @tailrec
      def recurse(chars: List[Char], remaining: Int, lastIndex: Int): BigInt = {
        if (remaining == 0) {
          BigInt(chars.reverse.mkString)
        } else {
          val endPoint = s.length + 1 - remaining
          val (nextIdx, nextChar) = findMaxBetween(s, lastIndex, endPoint)
          recurse(nextChar :: chars, remaining - 1, nextIdx + 1)
        }
      }

      recurse(List.empty, 12, 0)
    }.sum

    println("Test: " + solve(testData))
    println("Actual: " + solve(numbers))
  }

  private def findMaxBetween(s: String,
                             start: Int,
                             end: Int): (Int, Char) = {
    @tailrec
    def recurse(idx: Int, bestIdx: Int, bestValue: Char): (Int, Char) =
      if (idx == end) (bestIdx, bestValue) else {
        val cur = s.charAt(idx)
        if (cur > bestValue) {
          recurse(idx + 1, idx, cur)
        } else {
          recurse(idx + 1, bestIdx, bestValue)
        }
      }

    recurse(start, -1, '0')
  }
}

